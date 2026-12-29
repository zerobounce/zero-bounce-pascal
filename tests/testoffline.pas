unit TestOffline;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry,
  ZbUtility, ZbGeneric, ZbValidation, ZbBulk, ZbPriority3, ZbStructures, ZbWarmup;

type
  TTestOffline = class(TTestCase)
  published
    procedure TestEndpointsAndOptions;
    procedure TestRejectsBeforeRequest;
    procedure TestErrorBodies;
    procedure TestBatchAccountAndPartial;
    procedure TestConcurrentKeys;
    procedure TestRedirectsAreNotFollowed;
    procedure TestReadTimeoutIsApplied;
    procedure TestConnectTimeoutIsApplied;
    procedure TestADownloadCutShortIsAnError;
    procedure TestAChunkedBodyCutShortIsAnError;
    procedure TestAnHtmlOrEmptyAnswerInPlaceOfAFileIsAnError;
    procedure TestTheDefaultTimeoutsReachEveryTransport;
    procedure TestEveryRequestFunctionRefusesPlainHttp;
    procedure TestBaseUrlsWithATrailingSlash;
    procedure TestAJsonAnswerCutShortIsAnErrorOnEveryTransport;
    procedure TestARefusedUploadCarriesNoStatus;
    procedure TestAnUploadAnsweredWithNoStatusLineIsATransportError;
    procedure TestAWhitespaceOnlyMessageGetsTheFixedText;
    procedure TestAKeyEchoedBeforeCombiningMarksIsMasked;
    procedure TestAUrlEncodedKeyIsMaskedWhateverTheCompilerChecks;
    procedure TestAWarmupTransportErrorIsRedacted;
    procedure TestEveryPublicCallRaisesZbExceptionWhenRefused;
    procedure TestAProtocolErrorIsAZbExceptionWithoutTheKey;
    procedure TestEveryPublicRequestFunctionIsInTheSweep;
    procedure TestNoErrorCarriesTheKey;
    procedure TestAnEmptyBodyIsASuccessOnlyForAnInboxPlacementDelete;
    procedure TestTheContentTypeAloneMakesA200AnError;
    procedure TestANonJson200IsAnErrorOnEveryJsonCall;
    procedure TestEveryJsonCallTakesOnlyStrictJson;
    procedure TestRedactionIsClosedUnderEncoding;
    procedure TestABodyStillHoldingTheKeyAfterMaskingIsDropped;
    procedure TestTypedCallsRejectJsonOfTheWrongShape;
    procedure TestADeeplyNestedBodyIsAnErrorOnEveryCall;
    procedure TestEachDecodeStepOfTheRedactionCheckIsNeeded;
    procedure TestANulInTheBodyDoesNotEndTheRedactionCheck;
    procedure TestTypedCallsRejectFieldsOfTheWrongType;
    procedure TestEveryFieldAModelReadsIsTypeChecked;
    procedure TestDocumentedExamplesStillParse;
    procedure TestEveryNestedValueOfAnExampleIsTypeChecked;
    procedure TestEveryNonRequiredKeyOfAnExampleMayBeMissing;
    procedure TestAMessageOnlyFinderOrDomainBodyIsAnErrorWhateverItsValue;
    procedure TestAMessageOnlyListIsJoinedWithALineFeed;
    procedure TestEveryHtmlSniffMarkerRefusesADownloadServedAsCsv;
    procedure TestADeadKeyOn200IsAnErrorOnEveryCall;
    procedure TestAContentEncodingIsNotReadAsAFile;
    procedure TestARequestWithNoMockLeavesNoLastBodyOrHeader;
    procedure TestAnAccentedKeyInAnErrorMessageIsRedactedWithoutCwstring;
    procedure TestTheFoldMatchesCanonicalAndCaseVariantsAndMasksTrailingMarks;
    procedure TestHtmlCharacterReferencesAreDecodedInGeneral;
    procedure TestAKeyEchoedAsAQuotEntityInAnHtmlTitleIsOmitted;
    procedure TestMoreInvisibleCodePointsAreRefusedAndTheKeyKept;
    procedure TestARefusedUrlLeavesNoBodyOrHeaderOfAnEarlierMock;
    procedure TestAJsonErrorBodyGivesItsMessageAndACsvBodyNone;
    procedure TestALongJsonListErrorBodyGetsTheFixedSentenceAndNoByteCut;
    procedure TestAMultipartFormValueWithALineBreakOrNulIsRefused;
    procedure TestTheMultipartBoundaryIsRandomAndTheFileArrivesIntact;
    procedure TestOnlyTheTopLevelSuccessFieldDecidesAFailure;
    procedure TestTheMultipartMockSetsUrlCalledOnTheResult;
    procedure TestTheFoldReadsEveryCaseOfALetterTheTablesMiss;
    procedure TestLigaturesAndHangulFoldLikeTheirSpelledOutForms;
    procedure TestAKeyOfOnlyCombiningMarksIsRefusedAndStillMasked;
    procedure TestAnHtmlTitleHoldingALatin1NameIsRedacted;
    procedure TestEveryRequestFunctionRecordsItsMethod;
    procedure TestTheLastBodyAndHeaderBelongToTheThread;
    procedure TestALongMessageWithNoPayloadIsKept;
    procedure TestAJsonArrayIsNotAMessage;
  end;

implementation

uses
  Sockets, SyncObjs, StrUtils, fpjson, jsonparser;

type
  TRecorded = record
    Method, Host, Path, Query, Body, ApiKey: String;
  end;

  TStubServer = class(TThread)
  public
    Port: Integer;
    ListenSock: LongInt;
    constructor Create;
    procedure Execute; override;
  end;

const
  SLOW_REPLY_MS = 1500;

var
  Stub: TStubServer;
  Gate: TCriticalSection;
  Recorded: array of TRecorded;

procedure Remember(const Item: TRecorded);
begin
  Gate.Enter;
  try
    SetLength(Recorded, Length(Recorded) + 1);
    Recorded[High(Recorded)] := Item;
  finally
    Gate.Leave;
  end;
end;

function UrlDecode(const Value: String): String;
var
  I: Integer;
begin
  Result := '';
  I := 1;
  while I <= Length(Value) do
  begin
    if (Value[I] = '%') and (I + 2 <= Length(Value)) then
    begin
      Result := Result + Chr(StrToInt('$' + Copy(Value, I + 1, 2)));
      Inc(I, 3);
    end
    else if Value[I] = '+' then
    begin
      Result := Result + ' ';
      Inc(I);
    end
    else
    begin
      Result := Result + Value[I];
      Inc(I);
    end;
  end;
end;

function QueryValue(const Query, Name: String): String;
var
  Parts: TStringArray;
  Part: String;
  Eq: Integer;
begin
  Result := '';
  Parts := Query.Split(['&']);
  for Part in Parts do
  begin
    Eq := Pos('=', Part);
    if (Eq > 0) and (Copy(Part, 1, Eq - 1) = Name) then
      Exit(UrlDecode(Copy(Part, Eq + 1, MaxInt)));
  end;
end;

function HeaderValue(const Headers, Name: String): String;
var
  Lines: TStringArray;
  Line, LowerName: String;
begin
  Result := '';
  LowerName := LowerCase(Name) + ':';
  Lines := Headers.Split([#10]);
  for Line in Lines do
  begin
    if Pos(LowerName, LowerCase(Trim(Line))) = 1 then
      Exit(Trim(Copy(Trim(Line), Length(Name) + 2, MaxInt)));
  end;
end;

function HtmlPage: String;
var
  I: Integer;
begin
  Result := '<!DOCTYPE html><html><head><title>Access denied | zerobounce.net | Zero Bounce</title></head><body>';
  for I := 1 to 20000 do
    Result := Result + '<p>blocked</p>';
  Result := Result + '</body></html>';
end;

function AnswerFor(const Item: TRecorded): String;
var
  Code, ContentType, Body: String;
  Length_: Integer;
begin
  Code := '200';
  ContentType := 'application/json';
  Body := '{"success":true,"message":"ok","file_id":"' + Item.ApiKey + '","file_name":"f.csv","email":"' +
    Item.ApiKey + '","domain":"' + Item.ApiKey + '","Credits":"7","total":1,"found":true,"active_in_days":"3","score":10,' +
    '"address":"' + Item.ApiKey + '","status":"valid","processed_at":"2018-01-01 00:00:00.000","other_domain_formats":[],' +
    '"start_date":"1/1/2018","end_date":"1/31/2018","upload_date":"2018-01-01T00:00:00","complete_percentage":"100%","file_status":"Complete"}';
  if Pos('redirect-', Item.ApiKey) = 1 then
  begin
    { Same host, so a client that followed it would be seen here. }
    Result := 'HTTP/1.1 302 Found' + #13#10 +
      'Location: http://127.0.0.1:' + IntToStr(Stub.Port) + '/followed?api_key=' + Item.ApiKey + #13#10 +
      'Content-Length: 0' + #13#10 +
      'Connection: close' + #13#10 + #13#10;
    Exit;
  end;
  if Pos('html-403-', Item.ApiKey) = 1 then
  begin
    Code := '403';
    ContentType := 'text/html; charset=UTF-8';
    Body := HtmlPage;
  end
  else if Pos('html-200-', Item.ApiKey) = 1 then
  begin
    ContentType := 'text/html; charset=UTF-8';
    Body := HtmlPage;
  end
  else if Pos('empty-', Item.ApiKey) = 1 then
    Body := ''
  else if Pos('malformed-', Item.ApiKey) = 1 then
    Body := '<<<not-json>>>' + StringOfChar('x', 5000)
  else if Pos('cf-json-', Item.ApiKey) = 1 then
  begin
    Code := '403';
    Body := '{"type":"https://developers.cloudflare.com/support/troubleshooting/http-status-codes/cloudflare-1xxx-errors/error-1020/",' +
      '"title":"Error 1020: Access denied","status":403,"error_code":1020,"cloudflare_error":true}';
  end
  else if Pos('double-error-', Item.ApiKey) = 1 then
  begin
    Code := '400';
    ContentType := 'text/plain';
    Body := 'Error: Error: api_key is invalid';
  end
  else if (Pos('validatebatch', Item.Path) > 0) and (Pos('batch-account-', Item.ApiKey) = 1) then
    Body := '{"email_batch":[],"errors":[{"email_address":"all","error":"Invalid API Key or your account ran out of credits"}]}'
  else if (Pos('validatebatch', Item.Path) > 0) and (Pos('batch-partial-', Item.ApiKey) = 1) then
    Body := '{"email_batch":[{"address":"good@example.com","status":"valid","processed_at":"2018-01-01 00:00:00.000"}],' +
      '"errors":[{"email_address":"bad@","error":"Invalid email address"}]}'
  else if Pos('getfile', Item.Path) > 0 then
  begin
    ContentType := 'application/octet-stream';
    Body := 'email' + LineEnding + Item.ApiKey + '@example.com' + LineEnding;
  end
  else if Pos('validatebatch', Item.Path) > 0 then
    Body := '{"email_batch":[{"address":"' + Item.ApiKey + '","status":"valid","processed_at":"2018-01-01 00:00:00.000"}],"errors":[]}'
  else if Pos('/validate', Item.Path) > 0 then
    Body := '{"address":"' + Item.ApiKey + '","status":"valid","processed_at":"2018-01-01 00:00:00.000"}'
  else if Pos('getcredits', Item.Path) > 0 then
    Body := '{"Credits":"7"}';
  { 'cutjson-': the whole, parsable answer, under a Content-Length 500 bytes
    longer, then the end of the connection. }
  Length_ := Length(Body);
  if Pos('cutjson-', Item.ApiKey) = 1 then
    Length_ := Length_ + 500;
  { 'badstatus-': a status line whose code is the key, which fphttpclient
    quotes in its own exception. }
  if Pos('badstatus-', Item.ApiKey) = 1 then
    Code := Item.ApiKey;
  Result := 'HTTP/1.1 ' + Code + ' OK' + #13#10 +
    'Content-Type: ' + ContentType + #13#10 +
    'Content-Length: ' + IntToStr(Length_) + #13#10 +
    'Connection: close' + #13#10 + #13#10 + Body;
end;

function ReadSome(Sock: LongInt): String;
var
  Buf: array[0..8191] of Byte;
  N: Integer;
begin
  N := fpRecv(Sock, @Buf, SizeOf(Buf), 0);
  if N <= 0 then
    Exit('');
  SetLength(Result, N);
  Move(Buf[0], Result[1], N);
end;

procedure HandleClient(Sock: LongInt);
var
  Raw, Headers, Body, Line, Target, Query: String;
  HeaderEnd, ContentLength, Space1, Space2, Q: Integer;
  Item: TRecorded;
  Reply: String;
begin
  Raw := '';
  repeat
    Raw := Raw + ReadSome(Sock);
    HeaderEnd := Pos(#13#10#13#10, Raw);
  until (HeaderEnd > 0) or (Raw = '') or (Length(Raw) > 2000000);
  if HeaderEnd = 0 then
  begin
    CloseSocket(Sock);
    Exit;
  end;
  Headers := Copy(Raw, 1, HeaderEnd - 1);
  Body := Copy(Raw, HeaderEnd + 4, MaxInt);
  ContentLength := StrToIntDef(HeaderValue(Headers, 'Content-Length'), 0);
  while Length(Body) < ContentLength do
    Body := Body + ReadSome(Sock);
  Line := Copy(Headers, 1, Pos(#13#10, Headers + #13#10) - 1);
  Space1 := Pos(' ', Line);
  Space2 := Pos(' ', Copy(Line, Space1 + 1, MaxInt));
  Target := Copy(Line, Space1 + 1, Space2 - 1);
  Q := Pos('?', Target);
  if Q = 0 then
  begin
    Item.Path := Target;
    Query := '';
  end
  else
  begin
    Item.Path := Copy(Target, 1, Q - 1);
    Query := Copy(Target, Q + 1, MaxInt);
  end;
  Item.Method := Copy(Line, 1, Space1 - 1);
  Item.Host := HeaderValue(Headers, 'Host');
  Item.Query := Query;
  Item.Body := Body;
  Item.ApiKey := QueryValue(Query, 'api_key');
  if Item.ApiKey = '' then
    Item.ApiKey := QueryValue(Body, 'api_key');
  if Item.ApiKey = '' then
  begin
    Q := Pos('"api_key"', Body);
    if Q > 0 then
    begin
      Q := Q + 9;
      while (Q <= Length(Body)) and (Body[Q] in [' ', ':', #9]) do
        Inc(Q);
      if (Q <= Length(Body)) and (Body[Q] = '"') then
      begin
        Inc(Q);
        Item.ApiKey := Copy(Body, Q, Pos('"', Copy(Body, Q, MaxInt)) - 1);
      end;
    end;
  end;
  { The Warmup API and the Inbox Placement Tester carry the key in a header. }
  if Item.ApiKey = '' then
    Item.ApiKey := HeaderValue(Headers, 'API-Key');
  if (Item.ApiKey = '') and (Pos('Bearer ', HeaderValue(Headers, 'Authorization')) = 1) then
    Item.ApiKey := Copy(HeaderValue(Headers, 'Authorization'), 8, MaxInt);
  if (Item.ApiKey = '') and (Pos('name="api_key"', Body) > 0) then
  begin
    Q := Pos('name="api_key"', Body);
    Q := Pos(#13#10#13#10, Copy(Body, Q, MaxInt));
    if Q > 0 then
    begin
      Item.ApiKey := Copy(Body, Pos('name="api_key"', Body) + Q + 3, 200);
      Item.ApiKey := Trim(Copy(Item.ApiKey, 1, Pos(#13#10, Item.ApiKey + #13#10) - 1));
    end;
  end;
  Sleep(Random(21));
  Remember(Item);
  if Pos('slow-', Item.ApiKey) = 1 then
  begin
    { Longer than the read timeout the test sets, then hang up without an
      answer: a client with no read timeout waits the whole time. }
    Sleep(SLOW_REPLY_MS);
    CloseSocket(Sock);
    Exit;
  end;
  if Pos('nostatus-', Item.ApiKey) = 1 then
  begin
    { The connection is closed with no status line at all. }
    CloseSocket(Sock);
    Exit;
  end;
  if (Pos('truncated-', Item.ApiKey) = 1) or (Pos('truncstall-', Item.ApiKey) = 1) then
  begin
    { A 200 header promising 1000 bytes, 26 of them, then the end of the
      connection - or, for 'truncstall-', silence past the read timeout. }
    Reply := 'HTTP/1.1 200 OK' + #13#10 + 'Content-Type: text/csv' + #13#10 +
      'Content-Length: 1000' + #13#10 + 'Connection: close' + #13#10 + #13#10 +
      'email' + #10 + 'partial@example.com' + #10;
    fpSend(Sock, PChar(Reply), Length(Reply), 0);
    if Pos('truncstall-', Item.ApiKey) = 1 then
      Sleep(SLOW_REPLY_MS);
    CloseSocket(Sock);
    Exit;
  end;
  if Pos('enc-', Item.ApiKey) = 1 then
  begin
    { A Content-Encoding on a CSV 200. 'enc-gzip-': a whole body (one a client
      that does not inflate would take for the file); 'enc-gzipcut-': 26 bytes
      of a promised 1000; 'enc-upper-': the same header in capitals with
      padding; 'enc-identity-': "identity" with 26 bytes of a promised 1000;
      'enc-identityok-': "identity" with the whole body. }
    Body := 'email' + #10 + 'partial@example.com' + #10;
    Reply := 'HTTP/1.1 200 OK' + #13#10 + 'Content-Type: text/csv' + #13#10;
    if Pos('enc-gzip-', Item.ApiKey) = 1 then
      Reply := Reply + 'Content-Encoding: gzip' + #13#10 + 'Content-Length: ' + IntToStr(Length(Body)) + #13#10
    else if Pos('enc-gzipcut-', Item.ApiKey) = 1 then
      Reply := Reply + 'Content-Encoding: gzip' + #13#10 + 'Content-Length: 1000' + #13#10
    else if Pos('enc-upper-', Item.ApiKey) = 1 then
      Reply := Reply + 'Content-Encoding:  GZIP ' + #13#10 + 'Content-Length: ' + IntToStr(Length(Body)) + #13#10
    else if Pos('enc-identity-', Item.ApiKey) = 1 then
      Reply := Reply + 'Content-Encoding: Identity' + #13#10 + 'Content-Length: 1000' + #13#10
    else
      Reply := Reply + 'Content-Encoding:  Identity ' + #13#10 + 'Content-Length: ' + IntToStr(Length(Body)) + #13#10;
    Reply := Reply + 'Connection: close' + #13#10 + #13#10 + Body;
    fpSend(Sock, PChar(Reply), Length(Reply), 0);
    CloseSocket(Sock);
    Exit;
  end;
  if (Pos('chunkcut-', Item.ApiKey) = 1) or (Pos('chunkend-', Item.ApiKey) = 1) or
     (Pos('chunkok-', Item.ApiKey) = 1) then
  begin
    { A chunked 200: 'chunkcut-' closes in the middle of a chunk that
      promised 64 bytes, 'chunkend-' after a whole chunk but before the last
      (empty) one, 'chunkok-' sends the whole body. }
    Reply := 'HTTP/1.1 200 OK' + #13#10 + 'Content-Type: text/csv' + #13#10 +
      'Transfer-Encoding: chunked' + #13#10 + 'Connection: close' + #13#10 + #13#10;
    if Pos('chunkcut-', Item.ApiKey) = 1 then
      Reply := Reply + '40' + #13#10 + 'email' + #10 + 'partial@example.com' + #10
    else
      Reply := Reply + '1a' + #13#10 + 'email' + #10 + 'partial@example.com' + #10 + #13#10;
    if Pos('chunkok-', Item.ApiKey) = 1 then
      Reply := Reply + '0' + #13#10 + #13#10;
    fpSend(Sock, PChar(Reply), Length(Reply), 0);
    CloseSocket(Sock);
    Exit;
  end;
  Reply := AnswerFor(Item);
  fpSend(Sock, PChar(Reply), Length(Reply), 0);
  CloseSocket(Sock);
end;

constructor TStubServer.Create;
var
  Addr: sockaddr_in;
  NameLen: TSockLen;
  Yes: LongInt;
begin
  inherited Create(True);
  FreeOnTerminate := False;
  ListenSock := fpSocket(AF_INET, SOCK_STREAM, 0);
  Yes := 1;
  fpSetSockOpt(ListenSock, SOL_SOCKET, SO_REUSEADDR, @Yes, SizeOf(Yes));
  Addr := Default(sockaddr_in);
  Addr.sin_family := AF_INET;
  Addr.sin_port := htons(0);
  Addr.sin_addr.s_addr := htonl($7F000001);
  if fpBind(ListenSock, @Addr, SizeOf(Addr)) <> 0 then
    raise Exception.Create('bind failed');
  fpListen(ListenSock, 32);
  NameLen := SizeOf(Addr);
  fpGetSockName(ListenSock, @Addr, @NameLen);
  Port := NToHS(Addr.sin_port);
end;

procedure TStubServer.Execute;
var
  Client: LongInt;
  Addr: sockaddr_in;
  NameLen: TSockLen;
begin
  while not Terminated do
  begin
    NameLen := SizeOf(Addr);
    Client := fpAccept(ListenSock, @Addr, @NameLen);
    if (Client >= 0) and not Terminated then
      HandleClient(Client)
    else if Client >= 0 then
      CloseSocket(Client);
  end;
  CloseSocket(ListenSock);
end;

procedure WakeStubAccept(APort: Integer);
{ Closing the listening socket does NOT reliably wake a thread blocked in
  accept() on Linux: POSIX leaves the behaviour undefined and there the call
  stays blocked until a connection actually arrives. That is why this suite
  finished on a macOS host but hung forever in Docker and in CI, where the
  job ran to GitHub's 6 hour limit and was cancelled. One throwaway loopback
  connection makes accept() return so the loop can observe Terminated. }
var
  Sock: LongInt;
  Addr: sockaddr_in;
begin
  if APort <= 0 then
    Exit;
  Sock := fpSocket(AF_INET, SOCK_STREAM, 0);
  if Sock < 0 then
    Exit;
  Addr := Default(sockaddr_in);
  Addr.sin_family := AF_INET;
  Addr.sin_port := htons(APort);
  Addr.sin_addr.s_addr := htonl($7F000001);
  fpConnect(Sock, @Addr, SizeOf(Addr));
  CloseSocket(Sock);
end;

procedure ClearRecorded;
begin
  Gate.Enter;
  try
    SetLength(Recorded, 0);
  finally
    Gate.Leave;
  end;
end;

function OnlyRequest: TRecorded;
begin
  Gate.Enter;
  try
    if Length(Recorded) <> 1 then
      raise Exception.CreateFmt('expected 1 request, got %d', [Length(Recorded)]);
    Result := Recorded[0];
  finally
    Gate.Leave;
  end;
end;

procedure EnsureStub;
begin
  if Stub <> nil then Exit;
  Gate := TCriticalSection.Create;
  Stub := TStubServer.Create;
  Stub.Start;
  Sleep(20);
end;

procedure UseStub(const Key: String);
begin
  EnsureStub;
  ZBInitialize(Key);
  ZbApiBaseURL := Format('http://127.0.0.1:%d/v2', [Stub.Port]);
  BULK_URI := ZbApiBaseURL;
  ZbBulkRootURL := Format('http://127.0.0.1:%d', [Stub.Port]);
  { The list evaluator and the Inbox Placement Tester are separate base URLs,
    not paths built from BULK_URI, so they have to be pointed at the stub too -
    otherwise these tests reach the live API. }
  ZbListEvaluatorURL := Format('http://127.0.0.1:%d/v2/listevaluator', [Stub.Port]);
  ZbInboxPlacementURL := Format('http://127.0.0.1:%d/api/ipt', [Stub.Port]);
  ZbWarmupBaseURL := Format('http://127.0.0.1:%d', [Stub.Port]);
  ZbWarmupInitialize(Key);
  ZbResponseMock := cDefaultMock;
end;

procedure UseDefaultUrls;
begin
  ZBInitialize('mock_api_key');
  BULK_URI := 'https://bulkapi.zerobounce.net/v2';
  ZbBulkRootURL := 'https://bulkapi.zerobounce.net';
  ZbListEvaluatorURL := 'https://bulkapi.zerobounce.net/v2/listevaluator';
  ZbInboxPlacementURL := 'https://bulkapi.zerobounce.net/api/ipt';
  ZbWarmupBaseURL := 'https://warmup-api.zerobounce.net';
  ZbWarmupInitialize('mock_warmup_key');
  ZbResponseMock := cDefaultMock;
end;

function CountRecorded(const Prefix: String): Integer;
var
  I: Integer;
begin
  Result := 0;
  Gate.Enter;
  try
    for I := 0 to High(Recorded) do
      if Pos(Prefix, Recorded[I].ApiKey) = 1 then
        Inc(Result);
  finally
    Gate.Leave;
  end;
end;

type
  { One call per transport: GET, JSON POST, form POST, multipart upload, and
    the method-and-header request the Warmup API and the Inbox Placement
    Tester use. }
  TTransport = (tpGet, tpJsonPost, tpFormPost, tpMultipart, tpWithHeader);

const
  TRANSPORT_NAMES: array[TTransport] of String = (
    'GET', 'JSON POST', 'form POST', 'multipart upload', 'request with header'
  );

procedure CallTransport(Transport: TTransport);
var
  Params: TZbBulkParams;
  Options: TZbValidateOptions;
begin
  case Transport of
    tpGet: ZbGetCredits;
    tpJsonPost: ZbBatchValidateEmails(['a@example.com']);
    tpFormPost:
      begin
        Options := ZbDefaultValidateOptions;
        Options.UsePost := 1;
        ZbValidateEmail('a@example.com', '', Options);
      end;
    tpMultipart:
      begin
        FillChar(Params, SizeOf(Params), 0);
        Params.EmailAddressColumn := 1;
        ZbBulkValidationFileSubmit('email' + LineEnding + 'a@example.com' + LineEnding, Params);
      end;
    tpWithHeader: ZbWarmupGetSeeds;
  end;
end;

procedure ExpectShort(const Msg: String);
begin
  if Length(Msg) >= 500 then
    raise Exception.Create('error is too long: ' + Copy(Msg, 1, 80));
  if (Pos('<html', LowerCase(Msg)) > 0) or (Pos('<!doctype', LowerCase(Msg)) > 0) or
     (Pos('<p>blocked</p>', Msg) > 0) or (Pos('Error: Error:', Msg) > 0) then
    raise Exception.Create(Msg);
end;

procedure TTestOffline.TestEndpointsAndOptions;
var
  Options: TZbValidateOptions;
  Batch: array[0..1] of TZbEmailAndIp;
  One: array[0..0] of TZbEmailAndIp;
  FileOpts: TZbBulkParams;
  GetOpts: TZbGetFileOptions;
  Finder: TZbEmailFinderSendFileOptions;
  DomainOpts: TZbDomainSearchSendFileOptions;
  S3: TZbValidateS3FileOptions;
  Score: TZbScoreS3FileOptions;
  Request: TRecorded;
  StartDate, EndDate: TDateTime;
begin
  EnsureStub;
  ClearRecorded;
  UseStub('credits-key');
  AssertEquals(7, ZbGetCredits);
  Request := OnlyRequest;
  AssertEquals('GET', Request.Method);
  AssertEquals('/v2/getcredits', Request.Path);
  AssertEquals('credits-key', Request.ApiKey);
  AssertTrue(Pos('127.0.0.1', Request.Host) > 0);

  ClearRecorded;
  UseStub('validate-key');
  Options := ZbDefaultValidateOptions;
  Options.ActivityData := 0;
  Options.VerifyPlus := 1;
  AssertEquals('validate-key', ZbValidateEmail('person@example.com', '', Options).Address);
  Request := OnlyRequest;
  AssertEquals('/v2/validate', Request.Path);
  AssertEquals('false', QueryValue(Request.Query, 'activity_data'));
  AssertEquals('true', QueryValue(Request.Query, 'verify_plus'));
  AssertEquals('', QueryValue(Request.Query, 'timeout'));

  ClearRecorded;
  Options := ZbDefaultValidateOptions;
  Options.UsePost := 1;
  Options.Timeout := 15;
  ZbValidateEmail('person@example.com', '203.0.113.5', Options);
  Request := OnlyRequest;
  AssertEquals('POST', Request.Method);
  AssertTrue(Pos('timeout=15', Request.Body) > 0);
  AssertTrue(Pos('activity_data', Request.Body) = 0);

  ClearRecorded;
  UseStub('batch-key');
  Batch[0].Email := 'a@example.com';
  Batch[0].Ip := '';
  Batch[1].Email := 'b@example.com';
  Batch[1].Ip := '203.0.113.9';
  AssertEquals('batch-key', ZbBatchValidateEmails(Batch).EmailBatch[0].Address);
  Request := OnlyRequest;
  AssertEquals('/v2/validatebatch', Request.Path);
  AssertTrue(Pos('"ip_address": null', Request.Body) > 0);
  AssertTrue(Pos('203.0.113.9', Request.Body) > 0);
  AssertTrue(Pos('timeout', Request.Body) = 0);

  ClearRecorded;
  One[0].Email := 'a@example.com';
  One[0].Ip := '0.0.0.0';
  Options := ZbDefaultValidateOptions;
  Options.Timeout := 30;
  Options.ActivityData := 0;
  Options.VerifyPlus := 1;
  ZbBatchValidateEmails(One, Options);
  Request := OnlyRequest;
  AssertTrue(Pos('30', Request.Body) > 0);
  AssertTrue(Pos('false', Request.Body) > 0);
  AssertTrue(Pos('0.0.0.0', Request.Body) > 0);

  ClearRecorded;
  UseStub('file-key');
  FillChar(FileOpts, SizeOf(FileOpts), 0);
  FileOpts.EmailAddressColumn := 0;
  FileOpts.HasHeaderRow := True;
  FileOpts.RemoveDuplicate := False;
  FileOpts.AllowPhase2Specified := True;
  FileOpts.AllowPhase2 := False;
  ZbBulkValidationFileSubmit('email,name', FileOpts);
  Request := OnlyRequest;
  AssertEquals('/v2/sendfile', Request.Path);
  AssertTrue(Pos('email_address_column', Request.Body) > 0);
  AssertTrue(Pos('has_header_row', Request.Body) > 0);
  AssertTrue(Pos('false', Request.Body) > 0);

  ClearRecorded;
  StartDate := EncodeDate(2018, 1, 1);
  EndDate := EncodeDate(2018, 1, 31);
  ZbGetApiUsage(StartDate, EndDate);
  AssertEquals('/v2/getapiusage', OnlyRequest.Path);
  ClearRecorded;
  ZbActivityData('person@example.com');
  AssertEquals('/v2/activity', OnlyRequest.Path);
  ClearRecorded;
  AssertEquals('file-key', ZbScoreEmail('person@example.com').Email);
  AssertEquals('GET', OnlyRequest.Method);
  AssertEquals('/v2/scoring', OnlyRequest.Path);
  ClearRecorded;
  ZbScoreEmailPost('person@example.com');
  AssertEquals('POST', OnlyRequest.Method);

  ClearRecorded;
  ZbFindEmailByDomain('example.com', 'Ada', 'M', 'Lovelace');
  Request := OnlyRequest;
  AssertEquals('/v2/guessformat', Request.Path);
  AssertEquals('GET', Request.Method);
  AssertEquals('example.com', QueryValue(Request.Query, 'domain'));
  AssertEquals('', QueryValue(Request.Query, 'company_name'));
  AssertEquals('Ada', QueryValue(Request.Query, 'first_name'));
  ClearRecorded;
  { The two-argument overload passes '' for the names it does not take, and a
    blank first_name= is a blank field rather than an omitted one. }
  ZbFindEmailByDomain('example.com', '');
  Request := OnlyRequest;
  AssertEquals('/v2/guessformat', Request.Path);
  AssertEquals('example.com', QueryValue(Request.Query, 'domain'));
  AssertTrue(
    'first_name should be absent: ' + Request.Query,
    Pos('first_name', Request.Query) = 0
  );
  ClearRecorded;
  ZbDomainSearchByCompanyName('ZeroBounce');
  AssertEquals('ZeroBounce', QueryValue(OnlyRequest.Query, 'company_name'));

  ClearRecorded;
  FillChar(Finder, SizeOf(Finder), 0);
  Finder.HasHeaderRowSpecified := True;
  Finder.HasHeaderRow := False;
  { One of the two name columns is required. }
  Finder.FirstNameColumn := 2;
  ZbSendEmailFinderFile('domain', 1, @Finder);
  Request := OnlyRequest;
  AssertEquals('POST', Request.Method);
  AssertEquals('/email-finder/sendfile', Request.Path);
  AssertTrue(Pos('first_name_column', Request.Body) > 0);
  AssertTrue(Pos('has_header_row', Request.Body) > 0);
  AssertTrue(Pos('false', Request.Body) > 0);
  ClearRecorded;
  ZbEmailFinderFileStatus('fid');
  AssertEquals('/email-finder/filestatus', OnlyRequest.Path);
  ClearRecorded;
  ZbEmailFinderResultFetch('fid');
  AssertEquals('/email-finder/getfile', OnlyRequest.Path);
  ClearRecorded;
  ZbEmailFinderResultDelete('fid');
  AssertEquals('/email-finder/deletefile', OnlyRequest.Path);
  ClearRecorded;
  FillChar(DomainOpts, SizeOf(DomainOpts), 0);
  DomainOpts.HasHeaderRowSpecified := True;
  DomainOpts.HasHeaderRow := False;
  ZbSendDomainSearchFile('company', 2, @DomainOpts);
  AssertEquals('/domain-search/sendfile', OnlyRequest.Path);
  ClearRecorded;
  ZbSendListEvaluatorFile('emails', 1);
  AssertEquals('/v2/listevaluator/', OnlyRequest.Path);
  ClearRecorded;
  AssertTrue(Pos('file-key', ZbGetListEvaluatorResult('fid')) > 0);
  ClearRecorded;
  ZbAddFilter('block', 'domain', 'example.com');
  AssertEquals('/v2/filters/add', OnlyRequest.Path);
  ClearRecorded;
  ZbListFilters(False);
  AssertEquals('GET', OnlyRequest.Method);
  ClearRecorded;
  ZbListFilters(True);
  AssertEquals('POST', OnlyRequest.Method);
  ClearRecorded;
  FillChar(S3, SizeOf(S3), 0);
  S3.FileName := 'inbox.csv';
  S3.ReturnUrl := 'https://example.com/done';
  S3.EmailAddressColumnSpecified := True;
  S3.EmailAddressColumn := 0;
  S3.HasHeaderRowSpecified := True;
  S3.HasHeaderRow := False;
  ZbValidateS3File(S3);
  Request := OnlyRequest;
  AssertEquals('/validateS3file', Request.Path);
  AssertTrue(Pos('email_address_column', Request.Body) > 0);
  AssertTrue(Pos('=0', Request.Body) > 0);
  ClearRecorded;
  FillChar(Score, SizeOf(Score), 0);
  Score.FileName := 'inbox.csv';
  Score.ReturnUrl := 'https://example.com/done';
  ZbScoreS3File(Score);
  AssertEquals('/scoreS3file', OnlyRequest.Path);
  ClearRecorded;
  ZbExportS3File('fid', 'bucket-out');
  AssertEquals('/exportS3file', OnlyRequest.Path);
  ClearRecorded;
  ZbListS3Files('', '');
  Request := OnlyRequest;
  AssertEquals('/listS3files', Request.Path);
  AssertEquals('', QueryValue(Request.Query, 'bucket'));
  FillChar(GetOpts, SizeOf(GetOpts), 0);
  GetOpts.DownloadType := ZB_DOWNLOAD_TYPE_PHASE_2;
  GetOpts.ActivityDataSpecified := True;
  GetOpts.ActivityData := True;
  ClearRecorded;
  ZbBulkValidationResultFetch('fid', @GetOpts);
  Request := OnlyRequest;
  AssertEquals('/v2/getfile', Request.Path);
  AssertEquals('phase_2', QueryValue(Request.Query, 'download_type'));
  AssertEquals('true', QueryValue(Request.Query, 'activity_data'));
end;

procedure TTestOffline.TestRejectsBeforeRequest;
var
  S3: TZbValidateS3FileOptions;
begin
  EnsureStub;
  ClearRecorded;
  ZBInitialize('');
  ZbApiBaseURL := Format('http://127.0.0.1:%d/v2', [Stub.Port]);
  try
    ZbGetCredits;
    Fail('missing key was sent');
  except
    on E: ZbException do
      AssertTrue(Pos('ZBInitialize', E.Message) > 0);
  end;
  try
    ZbFindEmailByDomain('example.com', 'Ada');
    Fail('missing key was sent');
  except
    on E: ZbException do ;
  end;
  FillChar(S3, SizeOf(S3), 0);
  S3.FileName := 'inbox.csv';
  { Both are required, and this case is about the key, not the arguments. }
  S3.ReturnUrl := 'https://example.com/done';
  try
    ZbValidateS3File(S3);
    Fail('missing key was sent');
  except
    on E: ZbException do ;
  end;
  AssertEquals(0, Length(Recorded));

  UseStub('keyed');
  try
    ZbValidateEmail('a@example.com', '', ZbDefaultValidateOptions);
  except
    on E: Exception do
      Fail(E.Message);
  end;
end;

procedure TTestOffline.TestErrorBodies;
begin
  EnsureStub;
  ClearRecorded;
  UseStub('html-403-user');
  try
    ZbGetCredits;
    Fail('html 403 succeeded');
  except
    on E: ZbException do
    begin
      ExpectShort(E.Message);
      AssertTrue(E.Message, Pos('Access denied', E.Message) > 0);
    end;
  end;

  UseStub('html-200-user');
  try
    ZbValidateEmail('a@example.com', '');
    Fail('html 200 succeeded');
  except
    on E: ZbException do
    begin
      ExpectShort(E.Message);
      AssertTrue(E.Message, Pos('Access denied', E.Message) > 0);
    end;
  end;

  UseStub('html-200-file');
  try
    if ZbBulkValidationResultFetch('fid').HasContent then
      Fail('html was saved as a file');
    Fail('html getfile succeeded');
  except
    on E: ZbException do
    begin
      ExpectShort(E.Message);
      AssertTrue(E.Message, Pos('Access denied', E.Message) > 0);
    end;
  end;

  UseStub('cf-json-user');
  try
    ZbGetCredits;
    Fail('cloudflare succeeded');
  except
    on E: ZbException do
    begin
      ExpectShort(E.Message);
      AssertTrue(E.Message, Pos('developers.cloudflare.com', E.Message) = 0);
      AssertTrue(E.Message, Pos('Access denied', E.Message) > 0);
    end;
  end;

  UseStub('empty-user');
  try
    ZbValidateEmail('a@example.com', '');
    Fail('empty succeeded');
  except
    on E: ZbException do
    begin
      ExpectShort(E.Message);
      AssertTrue(E.Message, Pos('Empty response', E.Message) > 0);
    end;
  end;

  UseStub('malformed-user');
  try
    ZbValidateEmail('a@example.com', '');
    Fail('malformed succeeded');
  except
    on E: ZbException do
    begin
      ExpectShort(E.Message);
      AssertTrue(E.Message, Pos('not valid JSON', E.Message) > 0);
      AssertTrue(E.Message, Pos('<<<not-json>>>', E.Message) = 0);
    end;
  end;

  UseStub('double-error-user');
  try
    ZbActivityData('a@example.com');
    Fail('double error succeeded');
  except
    on E: ZbException do
    begin
      ExpectShort(E.Message);
      AssertTrue(E.Message, Pos('api_key is invalid', E.Message) > 0);
      AssertTrue(E.Message, Pos('Error: Error:', E.Message) = 0);
    end;
  end;
end;

procedure TTestOffline.TestBatchAccountAndPartial;
var
  Emails: array[0..1] of TZbEmailAndIp;
  Batch: TZBBatchValidation;
begin
  EnsureStub;
  UseStub('batch-account-user');
  Emails[0].Email := 'a@example.com';
  Emails[0].Ip := '';
  try
    ZbBatchValidateEmails(Emails);
    Fail('account error succeeded');
  except
    on E: ZbException do
    begin
      ExpectShort(E.Message);
      AssertTrue(Pos('Invalid API Key', E.Message) > 0);
      AssertTrue(Pos('ran out of credits', E.Message) > 0);
    end;
  end;

  UseStub('batch-partial-user');
  Emails[0].Email := 'good@example.com';
  Emails[1].Email := 'bad@';
  Batch := ZbBatchValidateEmails(Emails);
  AssertEquals('good@example.com', Batch.EmailBatch[0].Address);
  AssertEquals('bad@', Batch.Errors[0].EmailAddress);
end;

type
  TConc = class(TThread)
  public
    Index: Integer;
    Echo: String;
    procedure Execute; override;
  end;

procedure TConc.Execute;
begin
  UseStub('conc-' + IntToStr(Index));
  Echo := ZbValidateEmail('person@example.com', '').Address;
end;

procedure TTestOffline.TestConcurrentKeys;
var
  Threads: array[0..11] of TConc;
  I, J, Seen: Integer;
begin
  EnsureStub;
  ClearRecorded;
  for I := 0 to High(Threads) do
  begin
    Threads[I] := TConc.Create(True);
    Threads[I].FreeOnTerminate := False;
    Threads[I].Index := I;
    Threads[I].Start;
  end;
  for I := 0 to High(Threads) do
  begin
    Threads[I].WaitFor;
    AssertEquals('conc-' + IntToStr(I), Threads[I].Echo);
    Threads[I].Free;
  end;
  AssertEquals(Length(Threads), Length(Recorded));
  for I := 0 to High(Threads) do
  begin
    Seen := 0;
    for J := 0 to High(Recorded) do
      if Recorded[J].ApiKey = 'conc-' + IntToStr(I) then
        Inc(Seen);
    AssertEquals(1, Seen);
  end;
end;

procedure TTestOffline.TestRedirectsAreNotFollowed;
var
  Transport: TTransport;
  Key: String;
begin
  { A redirect could carry the key to another host. Every transport must
    stop at the 302, and report it as an error with its status. }
  EnsureStub;
  try
    for Transport := Low(TTransport) to High(TTransport) do
    begin
      Key := 'redirect-' + IntToStr(Ord(Transport));
      UseStub(Key);
      ClearRecorded;
      try
        CallTransport(Transport);
        Fail(TRANSPORT_NAMES[Transport] + ': a redirect was returned as a result');
      except
        on E: ZbException do
          AssertEquals(TRANSPORT_NAMES[Transport] + ': ' + E.Message, 302, E.StatusCode);
      end;
      { Only the first request reached the stub; nothing went to /followed. }
      AssertEquals(TRANSPORT_NAMES[Transport] + ' followed the redirect', 1, Length(Recorded));
      AssertTrue(TRANSPORT_NAMES[Transport], Pos('/followed', OnlyRequest.Path) = 0);
    end;
  finally
    UseDefaultUrls;
  end;
end;

procedure TTestOffline.TestReadTimeoutIsApplied;
const
  TEST_READ_TIMEOUT_MS = 200;
var
  Transport: TTransport;
  Started, Elapsed: QWord;
  SavedRead: Integer;
  Raised: Boolean;
  Calls: Integer;
begin
  { The stub holds every 'slow-' request longer than the read timeout and
    then hangs up. A transport that sets no read timeout waits it out. }
  EnsureStub;
  SavedRead := ZbReadTimeoutMs;
  Calls := 0;
  ClearRecorded;
  try
    ZbReadTimeoutMs := TEST_READ_TIMEOUT_MS;
    for Transport := Low(TTransport) to High(TTransport) do
    begin
      UseStub('slow-' + IntToStr(Ord(Transport)));
      Raised := False;
      Started := GetTickCount64;
      try
        CallTransport(Transport);
      except
        on E: Exception do
        begin
          Raised := True;
          AssertTrue(TRANSPORT_NAMES[Transport] + ' leaked the key: ' + E.Message,
            Pos('slow-', E.Message) = 0);
        end;
      end;
      Elapsed := GetTickCount64 - Started;
      Inc(Calls);
      AssertTrue(TRANSPORT_NAMES[Transport] + ': a stalled response should time out', Raised);
      AssertTrue(Format('%s: took %d ms with a %d ms read timeout',
        [TRANSPORT_NAMES[Transport], Elapsed, TEST_READ_TIMEOUT_MS]),
        Elapsed < SLOW_REPLY_MS - 300);
    end;
  finally
    ZbReadTimeoutMs := SavedRead;
    { Let the stub work through the stalled connections, so they do not land
      in a later test's recorded requests. }
    Started := GetTickCount64;
    while (CountRecorded('slow-') < Calls) and (GetTickCount64 - Started < 15000) do
      Sleep(50);
    Sleep(SLOW_REPLY_MS + 200);
    ClearRecorded;
    UseDefaultUrls;
  end;
end;

procedure TTestOffline.TestConnectTimeoutIsApplied;
const
  { fphttpclient counts the connect timeout in whole seconds; its own default
    is 3000 ms, so a transport that does not set ZbConnectTimeoutMs takes 3 s. }
  TEST_CONNECT_TIMEOUT_MS = 1000;
  { TEST-NET-1 (RFC 5737): never routed, so a connection attempt gets no answer. }
  UNANSWERED = 'https://192.0.2.1';
var
  Transport: TTransport;
  Started, Elapsed: QWord;
  SavedConnect, SavedRead: Integer;
  Raised: Boolean;
begin
  SavedConnect := ZbConnectTimeoutMs;
  SavedRead := ZbReadTimeoutMs;
  try
    ZbConnectTimeoutMs := TEST_CONNECT_TIMEOUT_MS;
    ZbReadTimeoutMs := 20000;
    for Transport := Low(TTransport) to High(TTransport) do
    begin
      ZBInitialize('connect-key');
      ZbApiBaseURL := UNANSWERED + '/v2';
      BULK_URI := ZbApiBaseURL;
      ZbBulkRootURL := UNANSWERED;
      ZbWarmupBaseURL := UNANSWERED;
      ZbWarmupInitialize('connect-key');
      ZbResponseMock := cDefaultMock;
      Raised := False;
      Started := GetTickCount64;
      try
        CallTransport(Transport);
      except
        on E: Exception do
        begin
          Raised := True;
          AssertTrue(TRANSPORT_NAMES[Transport] + ' leaked the key: ' + E.Message,
            Pos('connect-key', E.Message) = 0);
        end;
      end;
      Elapsed := GetTickCount64 - Started;
      { With no route at all (a container without a network) the attempt fails
        at once, and the timeout is never reached: nothing to measure. }
      if Elapsed < TEST_CONNECT_TIMEOUT_MS div 2 then
        Ignore(Format('192.0.2.1 is refused at once here (%d ms), so the connect timeout cannot be measured', [Elapsed]));
      AssertTrue(TRANSPORT_NAMES[Transport] + ': an unanswered connection should time out', Raised);
      AssertTrue(Format('%s: took %d ms with a %d ms connect timeout',
        [TRANSPORT_NAMES[Transport], Elapsed, TEST_CONNECT_TIMEOUT_MS]),
        Elapsed < 2500);
    end;
  finally
    ZbConnectTimeoutMs := SavedConnect;
    ZbReadTimeoutMs := SavedRead;
    UseDefaultUrls;
  end;
end;

procedure TTestOffline.TestAChunkedBodyCutShortIsAnError;
type
  TDownload = (dlValidation, dlScoring, dlEmailFinder, dlDomainSearch, dlWarmupSeeds);
const
  DOWNLOAD_NAMES: array[TDownload] of String = (
    'ZbBulkValidationResultFetch', 'ZbAiScoringResultFetch', 'ZbEmailFinderResultFetch',
    'ZbDomainSearchResultFetch', 'ZbWarmupDownloadSeeds'
  );
  CUTS: array[0..1] of String = ('chunkcut-', 'chunkend-');
var
  Download: TDownload;
  Cut: Integer;
  Content, Message: String;
  Raised: Boolean;

  function Run(D: TDownload): String;
  begin
    case D of
      dlValidation: Result := ZbBulkValidationResultFetch('fid').Content;
      dlScoring: Result := ZbAiScoringResultFetch('fid').Content;
      dlEmailFinder: Result := ZbEmailFinderResultFetch('fid').Content;
      dlDomainSearch: Result := ZbDomainSearchResultFetch('fid').Content;
      dlWarmupSeeds: Result := ZbWarmupDownloadSeeds('');
    end;
  end;

begin
  { fphttpclient reads a chunked body until its last, empty chunk - or until
    the connection closes, which it does not report. A body cut there used to
    come back as the whole file. }
  EnsureStub;
  try
    for Download := Low(TDownload) to High(TDownload) do
    begin
      for Cut := Low(CUTS) to High(CUTS) do
      begin
        UseStub(CUTS[Cut] + IntToStr(Ord(Download)));
        Raised := False;
        Message := '';
        try
          Run(Download);
        except
          on E: Exception do
          begin
            Raised := True;
            Message := E.Message;
          end;
        end;
        AssertTrue(DOWNLOAD_NAMES[Download] + ' ' + CUTS[Cut] + ': a chunked body cut short should be an error',
          Raised);
        AssertTrue(DOWNLOAD_NAMES[Download] + ': ' + Message, Pos('cut short', Message) > 0);
        AssertTrue(DOWNLOAD_NAMES[Download] + ' leaked the key: ' + Message, Pos(CUTS[Cut], Message) = 0);
      end;
      { The same body with its last chunk is the whole file. }
      UseStub('chunkok-' + IntToStr(Ord(Download)));
      Content := Run(Download);
      AssertEquals(DOWNLOAD_NAMES[Download] + ': a whole chunked body',
        'email' + #10 + 'partial@example.com' + #10, Content);
    end;
  finally
    UseDefaultUrls;
  end;
end;

procedure TTestOffline.TestAnHtmlOrEmptyAnswerInPlaceOfAFileIsAnError;
type
  TDownload = (dlValidation, dlScoring, dlEmailFinder, dlDomainSearch);
const
  DOWNLOAD_NAMES: array[TDownload] of String = (
    'ZbBulkValidationResultFetch', 'ZbAiScoringResultFetch', 'ZbEmailFinderResultFetch',
    'ZbDomainSearchResultFetch'
  );
  { A proxy page that does not look like HTML, under an HTML content type in
    any case, and an empty body under file content types. }
  BODIES: array[0..3] of String = ('<p>Access denied by proxy</p>', 'Access denied', '', '');
  TYPES: array[0..3] of String = ('text/html', 'TEXT/HTML; charset=UTF-8', 'text/csv',
    'application/octet-stream');
var
  Download: TDownload;
  I: Integer;
  Raised: Boolean;
  Status: Integer;
  Label_: String;
begin
  try
    for I := Low(BODIES) to High(BODIES) do
      for Download := Low(TDownload) to High(TDownload) do
      begin
        UseDefaultUrls;
        ZBMockResponse(200, BODIES[I], TYPES[I]);
        Label_ := Format('%s: %s under %s', [DOWNLOAD_NAMES[Download], QuotedStr(BODIES[I]), TYPES[I]]);
        Raised := False;
        Status := -1;
        try
          case Download of
            dlValidation: ZbBulkValidationResultFetch('fid');
            dlScoring: ZbAiScoringResultFetch('fid');
            dlEmailFinder: ZbEmailFinderResultFetch('fid');
            dlDomainSearch: ZbDomainSearchResultFetch('fid');
          end;
        except
          on E: ZbException do
          begin
            Raised := True;
            Status := E.StatusCode;
          end;
        end;
        AssertTrue(Label_ + ' should be an error', Raised);
        AssertEquals(Label_, 200, Status);
      end;
  finally
    UseDefaultUrls;
  end;
end;

procedure TTestOffline.TestTheDefaultTimeoutsReachEveryTransport;
var
  Transport: TTransport;
  ConnectMs, ReadMs: Integer;
begin
  { Nothing here sets a timeout: what each transport's client ran with is the
    SDK's default, 30 s to connect and 120 s to read. }
  EnsureStub;
  AssertEquals('ZbConnectTimeoutMs default', 30000, ZbConnectTimeoutMs);
  AssertEquals('ZbReadTimeoutMs default', 120000, ZbReadTimeoutMs);
  try
    for Transport := Low(TTransport) to High(TTransport) do
    begin
      UseStub('timeouts-' + IntToStr(Ord(Transport)));
      try
        CallTransport(Transport);
      except
        on E: Exception do
          ;
      end;
      ZbLastRequestTimeouts(ConnectMs, ReadMs);
      AssertEquals(TRANSPORT_NAMES[Transport] + ' connect timeout', 30000, ConnectMs);
      AssertEquals(TRANSPORT_NAMES[Transport] + ' read timeout', 120000, ReadMs);
    end;
  finally
    UseDefaultUrls;
  end;
end;

procedure TTestOffline.TestADownloadCutShortIsAnError;
type
  TDownload = (dlValidation, dlValidationWithOptions, dlScoring, dlScoringWithOptions,
    dlEmailFinder, dlDomainSearch, dlWarmupSeeds);
const
  DOWNLOAD_NAMES: array[TDownload] of String = (
    'ZbBulkValidationResultFetch', 'ZbBulkValidationResultFetch(options)', 'ZbAiScoringResultFetch',
    'ZbAiScoringResultFetch(options)', 'ZbEmailFinderResultFetch', 'ZbDomainSearchResultFetch',
    'ZbWarmupDownloadSeeds'
  );
var
  Download: TDownload;
  Options: TZbGetFileOptions;
  Saved, Message: String;
  Raised: Boolean;
  SavedRead: Integer;
  Started: QWord;

  procedure Run(D: TDownload);
  begin
    case D of
      dlValidation: ZbBulkValidationResultFetch('fid');
      dlValidationWithOptions: ZbBulkValidationResultFetch('fid', @Options);
      dlScoring: ZbAiScoringResultFetch('fid');
      dlScoringWithOptions: ZbAiScoringResultFetch('fid', @Options);
      dlEmailFinder: ZbEmailFinderResultFetch('fid');
      dlDomainSearch: ZbDomainSearchResultFetch('fid');
      dlWarmupSeeds: ZbWarmupDownloadSeeds(Saved);
    end;
  end;

begin
  { The server promises 1000 bytes, sends 26 and closes the connection. Every
    download used to hand back the 26 bytes as the whole file. }
  EnsureStub;
  Options := Default(TZbGetFileOptions);
  Options.DownloadType := 'combined';
  Saved := GetTempDir + 'zb-pascal-cut-short-' + IntToStr(GetProcessID) + '.csv';
  DeleteFile(Saved);
  for Download := Low(TDownload) to High(TDownload) do
  begin
    UseStub('truncated-' + IntToStr(Ord(Download)));
    Raised := False;
    Message := '';
    try
      Run(Download);
    except
      on E: Exception do
      begin
        Raised := True;
        Message := E.Message;
      end;
    end;
    AssertTrue(DOWNLOAD_NAMES[Download] + ': a body cut short should be an error', Raised);
    AssertTrue(DOWNLOAD_NAMES[Download] + ': ' + Message, Pos('cut short', Message) > 0);
    AssertTrue(DOWNLOAD_NAMES[Download] + ' leaked the key: ' + Message, Pos('truncated-', Message) = 0);
  end;
  AssertFalse('ZbWarmupDownloadSeeds saved the partial file', FileExists(Saved));

  { 26 bytes, then silence past the read timeout. }
  SavedRead := ZbReadTimeoutMs;
  try
    ZbReadTimeoutMs := 200;
    UseStub('truncstall-1');
    Raised := False;
    try
      ZbBulkValidationResultFetch('fid');
    except
      on E: Exception do
        Raised := True;
    end;
    AssertTrue('a body that stalls part-way should be an error', Raised);
  finally
    ZbReadTimeoutMs := SavedRead;
    { Let the stub finish the stalled connection before the next test. }
    Started := GetTickCount64;
    while (CountRecorded('truncstall-') < 1) and (GetTickCount64 - Started < 15000) do
      Sleep(50);
    Sleep(SLOW_REPLY_MS + 200);
    ClearRecorded;
    UseDefaultUrls;
  end;
end;

procedure TTestOffline.TestAContentEncodingIsNotReadAsAFile;
type
  TDownload = (dlValidation, dlValidationWithOptions, dlScoring, dlScoringWithOptions,
    dlEmailFinder, dlDomainSearch, dlWarmupSeeds, dlWarmupStatistics);
const
  DOWNLOAD_NAMES: array[TDownload] of String = (
    'ZbBulkValidationResultFetch', 'ZbBulkValidationResultFetch(options)', 'ZbAiScoringResultFetch',
    'ZbAiScoringResultFetch(options)', 'ZbEmailFinderResultFetch', 'ZbDomainSearchResultFetch',
    'ZbWarmupDownloadSeeds', 'ZbWarmupDownloadStatistics'
  );
  { What a file already at the path holds before a Warmup download. }
  KEPT = 'kept-before-the-download';
  ENCODING_MESSAGE = 'The response from ZeroBounce used a content encoding this client does not read.';
  { Keys the stub answers with a Content-Encoding header. }
  REFUSED_KEYS: array[0..2] of String = ('enc-gzip-', 'enc-gzipcut-', 'enc-upper-');
var
  Download: TDownload;
  Options: TZbGetFileOptions;
  Saved, Message: String;
  Raised: Boolean;
  Status, K: Integer;

  procedure Run(D: TDownload);
  begin
    case D of
      dlValidation: ZbBulkValidationResultFetch('fid');
      dlValidationWithOptions: ZbBulkValidationResultFetch('fid', @Options);
      dlScoring: ZbAiScoringResultFetch('fid');
      dlScoringWithOptions: ZbAiScoringResultFetch('fid', @Options);
      dlEmailFinder: ZbEmailFinderResultFetch('fid');
      dlDomainSearch: ZbDomainSearchResultFetch('fid');
      dlWarmupSeeds: ZbWarmupDownloadSeeds(Saved);
      dlWarmupStatistics: ZbWarmupDownloadStatistics('sender@example.com', Saved);
    end;
  end;

  function WritesAFile(D: TDownload): Boolean;
  begin
    Result := D in [dlWarmupSeeds, dlWarmupStatistics];
  end;

  { A file at the path before a Warmup download, so that a refused one can be
    seen to leave it alone; no file for the others. }
  procedure Seed(D: TDownload);
  var
    Lines: TStringList;
  begin
    DeleteFile(Saved);
    if not WritesAFile(D) then
      Exit;
    Lines := TStringList.Create;
    try
      Lines.Add(KEPT);
      Lines.SaveToFile(Saved);
    finally
      Lines.Free;
    end;
  end;

  { What is at the path: '' when nothing is. }
  function SavedText: String;
  var
    Lines: TStringList;
  begin
    Result := '';
    if not FileExists(Saved) then
      Exit;
    Lines := TStringList.Create;
    try
      Lines.LoadFromFile(Saved);
      Result := Trim(Lines.Text);
    finally
      Lines.Free;
    end;
  end;

  { Raised: whether Run(D) did; then Message and Status say what with. }
  procedure Try_(D: TDownload);
  begin
    Raised := False;
    Message := '';
    Status := -1;
    try
      Run(D);
    except
      on E: ZbException do
      begin
        Raised := True;
        Message := E.Message;
        Status := E.StatusCode;
      end;
    end;
  end;

begin
  { A gzip body would be saved as the file (a short one slipped past the
    length check altogether): none of these may come back as a file. }
  EnsureStub;
  Options := Default(TZbGetFileOptions);
  Options.DownloadType := 'combined';
  Saved := GetTempDir + 'zb-pascal-encoding-' + IntToStr(GetProcessID) + '.csv';
  DeleteFile(Saved);
  try
    for Download := Low(TDownload) to High(TDownload) do
    begin
      for K := Low(REFUSED_KEYS) to High(REFUSED_KEYS) do
      begin
        UseStub(REFUSED_KEYS[K] + IntToStr(Ord(Download)));
        Seed(Download);
        Try_(Download);
        AssertTrue(DOWNLOAD_NAMES[Download] + ' ' + REFUSED_KEYS[K] + ': an encoded body should be an error', Raised);
        AssertEquals(DOWNLOAD_NAMES[Download] + ' ' + REFUSED_KEYS[K], ENCODING_MESSAGE, Message);
        AssertEquals(DOWNLOAD_NAMES[Download] + ' ' + REFUSED_KEYS[K] + ' status', 0, Status);
        AssertEquals(DOWNLOAD_NAMES[Download] + ' ' + REFUSED_KEYS[K] + ' header value in message', 0,
          Pos('gzip', LowerCase(Message)));
        if WritesAFile(Download) then
          AssertEquals(DOWNLOAD_NAMES[Download] + ' ' + REFUSED_KEYS[K] + ' kept the file at the path',
            KEPT, SavedText)
        else
          AssertFalse(DOWNLOAD_NAMES[Download] + ' saved an encoded body', FileExists(Saved));
      end;
      { "identity" is the length check as for any body: cut short... }
      UseStub('enc-identity-' + IntToStr(Ord(Download)));
      Seed(Download);
      Try_(Download);
      AssertTrue(DOWNLOAD_NAMES[Download] + ': a cut-short identity body should be an error', Raised);
      AssertTrue(DOWNLOAD_NAMES[Download] + ': ' + Message, Pos('cut short', Message) > 0);
      if WritesAFile(Download) then
        AssertEquals(DOWNLOAD_NAMES[Download] + ' kept the file at the path after a cut-short body',
          KEPT, SavedText)
      else
        AssertFalse(DOWNLOAD_NAMES[Download] + ' saved a cut-short identity body', FileExists(Saved));
      { ... and whole is the file. }
      UseStub('enc-identityok-' + IntToStr(Ord(Download)));
      Seed(Download);
      Try_(Download);
      AssertFalse(DOWNLOAD_NAMES[Download] + ': a whole identity body is a file: ' + Message, Raised);
      if WritesAFile(Download) then
      begin
        AssertTrue(DOWNLOAD_NAMES[Download] + ': the identity body was saved', FileExists(Saved));
        AssertTrue(DOWNLOAD_NAMES[Download] + ': it replaced the file at the path', SavedText <> KEPT);
        DeleteFile(Saved);
      end;
    end;
  finally
    DeleteFile(Saved);
    ClearRecorded;
    UseDefaultUrls;
  end;
end;

procedure TTestOffline.TestARequestWithNoMockLeavesNoLastBodyOrHeader;
var
  Url: String;

  { What a request does with the stub's answer is not the point: it may well
    raise. }
  procedure Swallow(Call: Integer);
  begin
    try
      case Call of
        0: ZBGetRequest(Url);
        1: ZBPostRequest(Url, '{"a":1}');
        2: ZBFormPostRequest(Url, 'a=b&api_key=k');
        3: ZBSendRequestWithHeader('PUT', Url, 'body', 'text/plain', 'X-Test', 'value');
      end;
    except
      on E: Exception do
        ;
    end;
  end;

var
  Call: Integer;
begin
  EnsureStub;
  try
    UseStub('lastreq-1');
    Url := ZbApiBaseURL + '/getcredits?api_key=lastreq-1';
    for Call := 0 to 3 do
    begin
      { A mock is installed: the request is recorded. }
      ZBMockResponse(200, '{"Credits":"1"}');
      ZBSendRequestWithHeader('PUT', Url, 'mock-body', 'text/plain', 'X-Test', 'mock-value');
      AssertEquals('mock body', 'mock-body', ZbLastRequestBody);
      AssertEquals('mock header', 'X-Test: mock-value', ZbLastRequestHeader);
      { No mock: nothing of the mock's request lingers. }
      ZbResponseMock := cDefaultMock;
      Swallow(Call);
      AssertEquals('call ' + IntToStr(Call) + ' body', '', ZbLastRequestBody);
      AssertEquals('call ' + IntToStr(Call) + ' header', '', ZbLastRequestHeader);
    end;
  finally
    ClearRecorded;
    UseDefaultUrls;
  end;
end;

{ One code point as the UTF-8 bytes of a string. }
function Utf8Of(CodePoint: Integer): String;
begin
  if CodePoint < $80 then
    Result := Chr(CodePoint)
  else if CodePoint < $800 then
    Result := Chr($C0 or (CodePoint shr 6)) + Chr($80 or (CodePoint and $3F))
  else if CodePoint < $10000 then
    Result := Chr($E0 or (CodePoint shr 12)) + Chr($80 or ((CodePoint shr 6) and $3F)) +
      Chr($80 or (CodePoint and $3F))
  else
    Result := Chr($F0 or (CodePoint shr 18)) + Chr($80 or ((CodePoint shr 12) and $3F)) +
      Chr($80 or ((CodePoint shr 6) and $3F)) + Chr($80 or (CodePoint and $3F));
end;

{ The message of the ZbException a GET of the current mock raises, or
  '(no exception)'. }
function MockedGetMessage: String;
begin
  Result := '(no exception)';
  try
    ZBGetRequest(ZbApiBaseURL + '/getcredits?api_key=ignored');
  except
    on E: ZbException do
      Result := E.Message;
  end;
end;

procedure TTestOffline.TestAnAccentedKeyInAnErrorMessageIsRedactedWithoutCwstring;
const
  { A key with an e acute, and one with a capital I with a dot above. }
  KEYS: array[0..1] of String = ('ke' + #$C3#$A9 + 'y-secret-1', 'ki' + #$C4#$B0 + '-secret-2');
var
  I: Integer;
  Message: String;
begin
  { This unit, and the console program, do not use cwstring: only ZbUtility
    links it. Without it FPC's conversion between UTF-8 and UTF-16 turns
    everything past ASCII into '?', so the message the JSON reader hands back
    has lost the accent and the key is not found in it. }
  try
    for I := Low(KEYS) to High(KEYS) do
    begin
      UseDefaultUrls;
      ZBInitialize(KEYS[I]);
      ZBMockResponse(200, '{"error":"Invalid API key ' + KEYS[I] + ' given"}', 'application/json');
      Message := MockedGetMessage;
      AssertEquals('key ' + IntToStr(I), 'Http Error: Invalid API key REDACTED given', Message);
    end;
  finally
    UseDefaultUrls;
  end;
end;

procedure TTestOffline.TestTheFoldMatchesCanonicalAndCaseVariantsAndMasksTrailingMarks;
const
  DOT = #$CC#$87;
  ACUTE = #$CC#$81;
var
  Secret: String;

  procedure Masked(const What, Echo: String);
  begin
    AssertEquals(What, 'echo [REDACTED] end', ZbMaskSecret('echo [' + Echo + '] end', Secret));
  end;

  procedure Kept(const What, Echo: String);
  begin
    AssertEquals(What, 'echo [' + Echo + '] end', ZbMaskSecret('echo [' + Echo + '] end', Secret));
  end;

begin
  { U+0130: a plain i, and i plus U+0307 (both fold to i). }
  Secret := 'pass' + #$C4#$B0 + 'word-7';
  Masked('U+0130 as a plain i', 'passiword-7');
  Masked('U+0130 as i and a dot', 'passi' + DOT + 'word-7');
  Masked('U+0130 as itself', Secret);
  Masked('U+0130 as I and a dot, upper case', 'PASSI' + DOT + 'WORD-7');
  { The sharp s, as SS. }
  Secret := 'stra' + #$C3#$9F + 'e-pass-8';
  Masked('sharp s as SS', 'STRASSE-PASS-8');
  Masked('sharp s as ss', 'strasse-pass-8');
  { An e acute, as e plus U+0301. }
  Secret := 'caf' + #$C3#$A9 + '-key-9';
  Masked('e acute as e and an acute', 'cafe' + ACUTE + '-key-9');
  Masked('e acute as E and an acute', 'CAFE' + ACUTE + '-KEY-9');
  Kept('e acute against a plain e', 'cafe-key-9');
  Masked('e acute as itself', Secret);
  { The other way round: the secret is written with the mark. }
  Secret := 'cafe' + ACUTE + '-key-10';
  Masked('e and an acute against an e acute', 'caf' + #$C3#$A9 + '-key-10');
  Masked('e and an acute against e and an acute', 'cafe' + ACUTE + '-key-10');
  { A mark in the middle of the echo, and a letter of another block. }
  Secret := 'ab12-cd';
  Kept('a mark inside the echo is another text', 'a' + ACUTE + 'b12-cd');
  Secret := #$E1#$BA#$A1 + 'bc-5';
  Masked('a with a dot below, decomposed', 'a' + #$CC#$A3 + 'bc-5');
  { A secret that starts with a combining mark is kept as it is: the mark is
    masked with the rest, and the text without it is another one. }
  Secret := DOT + 'secrettext-3';
  AssertEquals('leading U+0307', 'echo [xREDACTED] end',
    ZbMaskSecret('echo [x' + DOT + 'secrettext-3] end', Secret));
  AssertEquals('leading U+0307, as it is', 'echo [REDACTED] end',
    ZbMaskSecret('echo [' + DOT + 'secrettext-3] end', Secret));
  Kept('leading U+0307, without it', 'secrettext-3');
  { A key followed by marks: the marks belong to the last character, and
    are masked with it (the raw key is not left in the text). }
  AssertEquals('marks after the key', 'x REDACTED y',
    ZbMaskSecret('x pass-11' + DOT + ACUTE + ' y', 'pass-11'));
  { The marks of one echo may come in another order: the canonical order. }
  Secret := 'a' + #$CC#$A3 + ACUTE + '-key-13';
  Masked('marks in canonical order', 'a' + ACUTE + #$CC#$A3 + '-key-13');
  { Text with marks and no echo of the key stays as it was. }
  AssertEquals('unrelated', 'e' + ACUTE + 'i' + DOT + ' stays',
    ZbMaskSecret('e' + ACUTE + 'i' + DOT + ' stays', 'unrelated-12'));
end;

procedure TTestOffline.TestAnUploadAnsweredWithNoStatusLineIsATransportError;
var
  Message: String;
  Status: Integer;
begin
  EnsureStub;
  UseStub('nostatus-1');
  Message := '';
  Status := -1;
  try
    try
      CallTransport(tpMultipart);
    except
      on E: ZbException do
      begin
        Message := E.Message;
        Status := E.StatusCode;
      end;
    end;
  finally
    ClearRecorded;
    UseDefaultUrls;
  end;
  AssertEquals('status', 0, Status);
  AssertTrue('wording: ' + Message, Pos('No HTTP response from ZeroBounce', Message) > 0);
  AssertTrue('not the empty-body text: ' + Message, Pos('Empty response', Message) = 0);
end;

procedure TTestOffline.TestAWhitespaceOnlyMessageGetsTheFixedText;
var
  Message: String;
begin
  ZBInitialize('ws-key', 'https://api.example.test/v2');
  ZBMockResponse(200, '{"message":"   "}', 'application/json');
  Message := '';
  try
    try
      ZbGetCredits;
    except
      on E: ZbException do
        Message := E.Message;
    end;
  finally
    ZbResponseMock := cDefaultMock;
  end;
  AssertTrue('fixed text: ' + Message, Pos('ZeroBounce returned an unexpected JSON response.', Message) > 0);
end;

procedure TTestOffline.TestAKeyEchoedBeforeCombiningMarksIsMasked;
const
  ACUTE = #$CC#$81;
  DOT = #$CC#$87;
var
  Marks: String;
  I: Integer;
begin
  AssertEquals('one mark', 'echo REDACTED end', ZbMaskSecret('echo abcdefgh' + ACUTE + ' end', 'abcdefgh'));
  Marks := '';
  for I := 1 to 20 do
    Marks := Marks + ACUTE;
  AssertEquals('twenty marks', 'echo REDACTED end', ZbMaskSecret('echo abcdefgh' + Marks + ' end', 'abcdefgh'));
  AssertEquals('inside quotes', 'echo "REDACTED" end', ZbMaskSecret('echo "abcdefgh' + ACUTE + '" end', 'abcdefgh'));
  { A secret that starts with U+0307, echoed after an i. }
  AssertEquals('leading U+0307 after an i', 'echo REDACTED end',
    ZbMaskSecret('echo i' + DOT + 'abcdefg end', DOT + 'abcdefg'));
  AssertEquals('leading U+0307 after an upper-case I', 'echo REDACTED end',
    ZbMaskSecret('echo I' + DOT + 'ABCDEFG end', DOT + 'abcdefg'));
  { A secret that ends in marks needs them: fewer is not a match. }
  AssertEquals('fewer marks', 'echo abcdefg' + ACUTE + ' end',
    ZbMaskSecret('echo abcdefg' + ACUTE + ' end', 'abcdefg' + ACUTE + DOT));
  AssertEquals('all the marks', 'echo REDACTED end',
    ZbMaskSecret('echo abcdefg' + ACUTE + DOT + ' end', 'abcdefg' + ACUTE + DOT));
end;

procedure TTestOffline.TestAUrlEncodedKeyIsMaskedWhateverTheCompilerChecks;
begin
  { The view hash multiplies past 64 bits: built with overflow and range
    checks (-Co -Cr) it must not raise. }
  AssertEquals('form-encoded', 'x REDACTED y', ZbMaskSecret('x a%26bcdefgh y', 'a&bcdefgh'));
  AssertEquals('encoded twice', ZB_SECRET_OMITTED_MESSAGE, ZbMaskSecret('x a%2526bcdefgh y', 'a&bcdefgh'));
end;

procedure TTestOffline.TestHtmlCharacterReferencesAreDecodedInGeneral;
type
  TCase = record
    Secret, Spelling: String;
  end;
const
  QUOTE_KEY = 'ab"cd-9z';
  APOS_KEY = 'ab''cd-9z';
  GT_KEY = 'ab>cd-9z';
var
  Cases: array of TCase;
  I: Integer;
  AcuteKey: String;

  procedure Add(const Secret, Spelling: String);
  begin
    SetLength(Cases, Length(Cases) + 1);
    Cases[High(Cases)].Secret := Secret;
    Cases[High(Cases)].Spelling := Spelling;
  end;

  procedure AddAll(const Secret, Before, After: String; const Refs: array of String);
  var
    K: Integer;
  begin
    for K := Low(Refs) to High(Refs) do
      Add(Secret, Before + Refs[K] + After);
  end;

begin
  AcuteKey := 'ab' + #$C3#$A9 + 'cd-9z';
  AddAll(QUOTE_KEY, 'ab', 'cd-9z', ['&#34;', '&#034;', '&#0000034;', '&#x22;', '&#X22;', '&#x0022;',
    '&quot;', '&QUOT;', '&Quot;']);
  AddAll(APOS_KEY, 'ab', 'cd-9z', ['&#39;', '&#039;', '&#x27;', '&#X27;', '&apos;', '&APOS;',
    '\x{27}', '\x{027}', '\47', '\047', '\x27', '&#x00027;']);
  AddAll(AcuteKey, 'ab', 'cd-9z', ['&#233;', '&#xE9;', '&#xe9;', '&#XE9;', '&#0233;',
    '&eacute;', '&Eacute;', '&EACUTE;']);
  { Names of the HTML 4 Latin-1 set and of the punctuation. }
  AddAll('ab' + Utf8Of($A0) + 'cd-9z', 'ab', 'cd-9z', ['&nbsp;', '&NBSP;', '&#160;', '&#xA0;']);
  AddAll('ab' + Utf8Of($DF) + 'cd-9z', 'ab', 'cd-9z', ['&szlig;']);
  AddAll('ab' + Utf8Of($FF) + 'cd-9z', 'ab', 'cd-9z', ['&yuml;']);
  AddAll('ab' + Utf8Of($B5) + 'cd-9z', 'ab', 'cd-9z', ['&micro;']);
  AddAll('ab(cd-9z', 'ab', 'cd-9z', ['&lpar;', '&LPAR;']);
  AddAll('ab)cd-9z', 'ab', 'cd-9z', ['&rpar;']);
  AddAll('ab.cd-9z', 'ab', 'cd-9z', ['&period;']);
  AddAll('ab'#10'cd-9z', 'ab', 'cd-9z', ['&NewLine;']);
  AddAll('ab'#9'cd-9z', 'ab', 'cd-9z', ['&Tab;']);
  { A numeric reference with no semicolon, when what follows it is not a digit. }
  AddAll(QUOTE_KEY, 'ab', 'cd-9z', ['&#34']);
  AddAll('ab"xy-9z', 'ab', 'xy-9z', ['&#x22', '&#X22']);
  AddAll('ab''', 'ab', '', ['&#39', '&#x27']);
  AddAll(GT_KEY, 'ab', 'cd-9z', ['&gt;', '&GT;', '&Gt;', '&#62;', '&#x3e;']);
  AddAll('ab<cd-9z', 'ab', 'cd-9z', ['&lt;', '&LT;', '&#60;']);
  AddAll('ab&cd-9z', 'ab', 'cd-9z', ['&amp;', '&AMP;', '&#38;']);
  for I := 0 to High(Cases) do
    AssertEquals(Cases[I].Spelling, ZB_SECRET_OMITTED_MESSAGE,
      ZbMaskSecret('echo [' + Cases[I].Spelling + '] end', Cases[I].Secret));
  { What is not a reference stays: a digit after a number with no semicolon (it
    is a longer number), a name with no semicolon, no digits, a code point
    past U+10FFFF, a surrogate. }
  AssertEquals('a digit follows', 'echo ab&#345cd-9z',
    ZbMaskSecret('echo ab&#345cd-9z', 'ab"5cd-9z'));
  AssertEquals('a hex digit follows', 'echo ab&#x22cd-9z',
    ZbMaskSecret('echo ab&#x22cd-9z', QUOTE_KEY));
  AssertEquals('a name needs its semicolon', 'echo ab&quotcd-9z',
    ZbMaskSecret('echo ab&quotcd-9z', QUOTE_KEY));
  { %u0027 is not an encoding anything reads. }
  AssertEquals('%u0027', 'echo ab%u0027cd-9z', ZbMaskSecret('echo ab%u0027cd-9z', APOS_KEY));
  AssertEquals('no digits', 'echo ab&#;cd-9z', ZbMaskSecret('echo ab&#;cd-9z', QUOTE_KEY));
  AssertEquals('past U+10FFFF', 'echo ab&#99999999999;cd-9z',
    ZbMaskSecret('echo ab&#99999999999;cd-9z', QUOTE_KEY));
  AssertEquals('a surrogate', 'echo ab&#xD800;cd-9z', ZbMaskSecret('echo ab&#xD800;cd-9z', QUOTE_KEY));
  AssertEquals('an unknown name', 'echo ab&bogus;cd-9z', ZbMaskSecret('echo ab&bogus;cd-9z', QUOTE_KEY));
end;

procedure TTestOffline.TestAKeyEchoedAsAQuotEntityInAnHtmlTitleIsOmitted;
const
  KEY = 'ab"cd-title-1';
var
  Message: String;
begin
  try
    UseDefaultUrls;
    ZBInitialize(KEY);
    ZBMockResponse(200,
      '<html><head><title>Bad key ab&quot;cd-title-1 here</title></head><body>x</body></html>',
      'text/html');
    Message := MockedGetMessage;
    AssertTrue(Message, Pos(ZB_SECRET_OMITTED_MESSAGE, Message) > 0);
    AssertEquals(Message, 0, Pos('cd-title-1', Message));
    AssertEquals(Message, 0, Pos('quot', Message));
    { The numeric spellings of the same quote. }
    ZBMockResponse(200,
      '<html><head><title>Bad key ab&#34;cd-title-1 here</title></head><body>x</body></html>',
      'text/html');
    Message := MockedGetMessage;
    AssertTrue(Message, Pos(ZB_SECRET_OMITTED_MESSAGE, Message) > 0);
    ZBMockResponse(200,
      '<html><head><title>Bad key ab&#X22;cd-title-1 here</title></head><body>x</body></html>',
      'text/html');
    Message := MockedGetMessage;
    AssertTrue(Message, Pos(ZB_SECRET_OMITTED_MESSAGE, Message) > 0);
    { Control: a title with no key in it is quoted. }
    ZBMockResponse(200, '<html><head><title>Bad gateway</title></head><body>x</body></html>', 'text/html');
    Message := MockedGetMessage;
    AssertEquals('Http Error: ZeroBounce returned an HTML error page ("Bad gateway") instead of an API response.',
      Message);
  finally
    UseDefaultUrls;
  end;
end;

procedure TTestOffline.TestMoreInvisibleCodePointsAreRefusedAndTheKeyKept;
const
  { U+110CD, U+13430, U+1343F, U+13447 and U+13455: one of each range. }
  POINTS: array[0..4] of Integer = ($110CD, $13430, $1343F, $13447, $13455);
  REFUSED = 'api_key has surrounding whitespace or control characters';
var
  I, J: Integer;
  Keys: array of String;
  Raised: Boolean;
  Message: String;
begin
  SetLength(Keys, 0);
  for I := Low(POINTS) to High(POINTS) do
  begin
    SetLength(Keys, Length(Keys) + 3);
    Keys[High(Keys) - 2] := 'ab' + Utf8Of(POINTS[I]) + 'cd';
    Keys[High(Keys) - 1] := Utf8Of(POINTS[I]) + 'abcd';
    Keys[High(Keys)] := 'abcd' + Utf8Of(POINTS[I]);
  end;
  try
    for J := 0 to High(Keys) do
    begin
      ZBInitialize('keep-this-key-3');
      Raised := False;
      Message := '';
      try
        ZBInitialize(Keys[J]);
      except
        on E: ZbException do
        begin
          Raised := True;
          Message := E.Message;
        end;
      end;
      AssertTrue('key ' + IntToStr(J) + ' was accepted', Raised);
      AssertEquals('key ' + IntToStr(J), REFUSED, Message);
      AssertEquals('the key already set stays', 'keep-this-key-3', ZbApiKey);
    end;
  finally
    UseDefaultUrls;
  end;
end;

procedure TTestOffline.TestARefusedUrlLeavesNoBodyOrHeaderOfAnEarlierMock;
const
  BAD_URL = 'http://example.com/refused';
var
  Call: Integer;
  Form: TStringList;
  Message: String;
begin
  try
    UseDefaultUrls;
    for Call := 0 to 4 do
    begin
      { A mock records its request. }
      ZBMockResponse(200, '{"Credits":"1"}');
      ZBSendRequestWithHeader('PUT', 'https://api.zerobounce.net/v2/x', 'mock-body', 'text/plain',
        'X-Test', 'mock-value');
      AssertEquals('mock body', 'mock-body', ZbLastRequestBody);
      AssertEquals('mock header', 'X-Test: mock-value', ZbLastRequestHeader);
      AssertEquals('mock method', 'PUT', ZbLastRequestMethod);
      { A request that is refused for its URL, whatever the mock. }
      Message := '(no exception)';
      Form := TStringList.Create;
      try
        Form.Add('a=b');
        try
          case Call of
            0: ZBGetRequest(BAD_URL);
            1: ZBPostRequest(BAD_URL, '{"a":1}');
            2: ZBFormPostRequest(BAD_URL, 'a=b');
            3: ZBSendRequestWithHeader('PUT', BAD_URL, 'body', 'text/plain', 'X-Test', 'value');
            4: ZBPostRequest(BAD_URL, Form, 'a,b');
          end;
        except
          on E: ZbException do
            Message := E.Message;
        end;
      finally
        Form.Free;
      end;
      AssertEquals('call ' + IntToStr(Call), 'url must be an https:// URL', Message);
      AssertEquals('call ' + IntToStr(Call) + ' body', '', ZbLastRequestBody);
      AssertEquals('call ' + IntToStr(Call) + ' header', '', ZbLastRequestHeader);
      AssertEquals('call ' + IntToStr(Call) + ' method', '', ZbLastRequestMethod);
    end;
  finally
    UseDefaultUrls;
  end;
end;

{ A JSON list on an error status is the API's own text (["Invalid key"]), up
  to 1000 characters; a longer one is the fixed sentence, never a cut at a byte
  count (which could split a UTF-8 character). }
procedure TTestOffline.TestALongJsonListErrorBodyGetsTheFixedSentenceAndNoByteCut;
var
  Body: String;
begin
  try
    UseDefaultUrls;
    Body := '["' + StringOfChar('x', 996) + '"]';
    AssertEquals(1000, Length(Body));
    ZBMockResponse(500, Body, 'application/json');
    AssertEquals('1000 characters are quoted whole', 'Http Error: ' + Body, MockedGetMessage);
    Body := '["' + StringOfChar('x', 997) + '"]';
    ZBMockResponse(500, Body, 'application/json');
    AssertEquals('1001 characters', 'Http Error: ZeroBounce returned an error response.', MockedGetMessage);
    { A multi-byte character across the old cut at byte 1000. }
    Body := '["' + StringOfChar('x', 995) + #$C3#$A9 + StringOfChar('y', 50) + '"]';
    ZBMockResponse(500, Body, 'application/json');
    AssertEquals('a long list with an accent', 'Http Error: ZeroBounce returned an error response.', MockedGetMessage);
    Body := '["' + StringOfChar('x', 50000) + '"]';
    ZBMockResponse(500, Body, 'application/json');
    AssertEquals('a very long list', 'Http Error: ZeroBounce returned an error response.', MockedGetMessage);
  finally
    UseDefaultUrls;
  end;
end;

{ The multipart form is built by the SDK: a line break or NUL in a value would
  start a form part of the caller's choosing. }
procedure TTestOffline.TestAMultipartFormValueWithALineBreakOrNulIsRefused;
const
  BAD: array[0..3] of String = (
    'https://cb.example/x'#13#10'--B'#13#10'Content-Disposition: form-data; name="remove_duplicate"'#13#10#13#10'true',
    'https://cb.example/x'#10'y', 'https://cb.example/x'#13'y', 'https://cb.example/x'#0'y');
var
  Params: TZbBulkParams;
  I: Integer;
  Raised: Boolean;
begin
  try
    UseDefaultUrls;
    ZBInitialize('multipart-key-1');
    for I := 0 to High(BAD) do
    begin
      FillChar(Params, SizeOf(Params), 0);
      Params.EmailAddressColumn := 1;
      Params.ReturnUrl := BAD[I];
      ZBMockResponse(200, '{"success":true,"message":"File Accepted","file_id":"x","file_name":"f"}');
      ZbResponseMock.UrlCalled := '';
      ZbLastRequestBody := '';
      Raised := False;
      try
        ZbBulkValidationFileSubmit('email'#10'a@example.com'#10, Params);
      except
        on E: ZbException do
        begin
          Raised := True;
          AssertTrue(E.Message, Pos('return_url', E.Message) > 0);
          AssertTrue(E.Message, Pos('line break', E.Message) > 0);
          AssertEquals('the value is not quoted', 0, Pos('cb.example', E.Message));
        end;
      end;
      AssertTrue('refused ' + IntToStr(I), Raised);
      AssertEquals('nothing sent ' + IntToStr(I), '', ZbResponseMock.UrlCalled);
      AssertEquals('no body ' + IntToStr(I), '', ZbLastRequestBody);
    end;
    { A return_url without them is sent. }
    FillChar(Params, SizeOf(Params), 0);
    Params.EmailAddressColumn := 1;
    Params.ReturnUrl := 'https://cb.example/x?a=1&b=2';
    ZBMockResponse(200, '{"success":true,"message":"File Accepted","file_id":"x","file_name":"f"}');
    ZbBulkValidationFileSubmit('email'#10'a@example.com'#10, Params);
    AssertTrue(ZbLastRequestBody, Pos('name="return_url"'#13#10#13#10'https://cb.example/x?a=1&b=2'#13#10, ZbLastRequestBody) > 0);
  finally
    UseDefaultUrls;
  end;
end;

{ The boundary is new for every request and occurs nowhere in the file: a CSV
  holding the old fixed boundary (or any other) goes out whole. }
procedure TTestOffline.TestTheMultipartBoundaryIsRandomAndTheFileArrivesIntact;
const
  OLD_BOUNDARY = '008C7F0A_multipart_boundary';
var
  Params: TZbBulkParams;
  Content, Header, Boundary, Body, First, Rest: String;
  At, Parts: Integer;
begin
  try
    UseDefaultUrls;
    ZBInitialize('multipart-key-2');
    FillChar(Params, SizeOf(Params), 0);
    Params.EmailAddressColumn := 1;
    Content := 'email'#13#10'--' + OLD_BOUNDARY + #13#10'--' + OLD_BOUNDARY + '--'#13#10'a@example.com'#13#10;
    ZBMockResponse(200, '{"success":true,"message":"File Accepted","file_id":"x","file_name":"f"}');
    ZbBulkValidationFileSubmit(Content, Params);
    Header := ZbLastRequestHeader;
    Body := ZbLastRequestBody;
    First := Header;
    AssertEquals('Content-Type: multipart/form-data; boundary=', Copy(Header, 1, 44));
    Boundary := Copy(Header, 45, MaxInt);
    AssertTrue(Boundary, Length(Boundary) >= 32);
    AssertEquals('not the fixed one', 0, Pos(OLD_BOUNDARY, Boundary));
    AssertEquals('not in the file', 0, Pos(Boundary, Content));
    AssertTrue('the file, whole', Pos(#13#10#13#10 + Content + #13#10'--' + Boundary + '--'#13#10, Body) > 0);
    { One part per form field plus the file, no more. }
    Parts := 0;
    Rest := Body;
    At := Pos('--' + Boundary + #13#10, Rest);
    while At > 0 do
    begin
      Inc(Parts);
      Rest := Copy(Rest, At + 1, MaxInt);
      At := Pos('--' + Boundary + #13#10, Rest);
    end;
    AssertEquals('parts', 5, Parts);
    AssertEquals('ends with the closing boundary', '--' + Boundary + '--'#13#10, Copy(Body, Length(Body) - Length(Boundary) - 5, MaxInt));
    { Another request, another boundary. }
    ZbBulkValidationFileSubmit(Content, Params);
    AssertTrue('a new boundary', ZbLastRequestHeader <> First);
  finally
    UseDefaultUrls;
  end;
end;

procedure TTestOffline.TestAJsonErrorBodyGivesItsMessageAndACsvBodyNone;
const
  CSV = 'email,name'#10'ada@example.com,Ada'#10;
var
  Long: String;

  procedure Expect(const What: String; Status: Integer; const Body, ContentType, Expected: String);
  begin
    ZBMockResponse(Status, Body, ContentType);
    AssertEquals(What, Expected, MockedGetMessage);
  end;

begin
  try
    UseDefaultUrls;
    Expect('success false, message', 200, '{"success":false,"message":"File cannot be found."}',
      'application/json', 'Http Error: File cannot be found.');
    Expect('400, message', 400, '{"success":false,"message":"File cannot be found."}',
      'application/json', 'Http Error: File cannot be found.');
    Expect('500, error', 500, '{"error":"Invalid API key"}', 'application/json',
      'Http Error: Invalid API key');
    Expect('500, error_message', 500, '{"error_message":"Quota used up"}', 'application/json',
      'Http Error: Quota used up');
    Expect('message before error', 500, '{"error":"second","message":"first"}', 'application/json',
      'Http Error: first');
    Expect('an empty message is skipped', 500, '{"message":"  ","error":"the error"}', 'application/json',
      'Http Error: the error');
    Expect('a message that is not a string', 500, '{"message":{"a":1}}', 'application/json',
      'Http Error: {"message":{"a":1}}');
    Expect('a list is not a message', 500, '{"error":["a","b"]}', 'application/json',
      'Http Error: {"error":["a","b"]}');
    { Too long to be quoted: stays the generic sentence, when it has no
      message field or when the message is itself too long. }
    Long := '{"success":false,"message":"' + StringOfChar('x', 1001) + '"}';
    Expect('over 1000 characters', 500, Long, 'application/json',
      'Http Error: ZeroBounce returned an error response.');
    Long := '{"success":false,"detail":"' + StringOfChar('x', 1000) + '"}';
    Expect('over 1000 characters, no message field', 500, Long, 'application/json',
      'Http Error: ZeroBounce returned an error response.');
    Long := '{"success":false,"message":"Short","pad":"' + StringOfChar('x', 2000) + '"}';
    Expect('a long body with a short message', 500, Long, 'application/json', 'Http Error: Short');
    { A CSV body is a file: it is not put into the message. }
    Expect('CSV, text/csv', 500, CSV, 'text/csv', 'Http Error: ZeroBounce returned an error response.');
    Expect('CSV, text/csv; charset', 500, CSV, 'text/csv; charset=utf-8',
      'Http Error: ZeroBounce returned an error response.');
    Expect('CSV, no content type', 500, CSV, '', 'Http Error: ZeroBounce returned an error response.');
    Expect('CSV, text/plain', 500, CSV, 'text/plain', 'Http Error: ZeroBounce returned an error response.');
    { A line of text with a comma in it is a message. }
    Expect('a message with a comma', 500, 'Error: Invalid key, try again', 'text/plain',
      'Http Error: Invalid key, try again');
    { An HTML page labelled text/csv is still an HTML page. }
    Expect('HTML as text/csv', 500, '<html><head><title>Bad gateway</title></head></html>', 'text/csv',
      'Http Error: ZeroBounce returned an HTML error page ("Bad gateway") instead of an API response.');
    { A JSON body labelled text/csv still gives its message. }
    Expect('JSON as text/csv', 500, '{"message":"Hello there"}', 'text/csv', 'Http Error: Hello there');
  finally
    UseDefaultUrls;
  end;
end;

procedure TTestOffline.TestOnlyTheTopLevelSuccessFieldDecidesAFailure;
const
  NESTED_FIRST = '{"meta":{"success":true},"success":false,"message":"File cannot be found."}';
begin
  { The first "success" in the text is the one of a nested object. }
  AssertTrue('nested true first', ZbSuccessMeansFailure(NESTED_FIRST));
  AssertFalse('nested false first', ZbSuccessMeansFailure('{"meta":{"success":false},"success":true}'));
  AssertFalse('nested false only', ZbSuccessMeansFailure('{"meta":{"success":false},"Credits":"5"}'));
  AssertFalse('a list of objects', ZbSuccessMeansFailure('{"rows":[{"success":false}],"success":true}'));
  AssertFalse('in a string value', ZbSuccessMeansFailure('{"message":"x \"success\": false","a":1}'));
  AssertFalse('in a string value, plain', ZbSuccessMeansFailure('{"message":"\"success\":false"}'));
  AssertTrue('upper case key', ZbSuccessMeansFailure('{"Success":"False"}'));
  AssertTrue('space before the colon', ZbSuccessMeansFailure('{"success" : false}'));
  AssertTrue('false as a string', ZbSuccessMeansFailure('{"success":"false"}'));
  AssertTrue('an escaped key', ZbSuccessMeansFailure('{"succ\u0065ss":false}'));
  AssertTrue('cut short', ZbSuccessMeansFailure('{"success":false,"mess'));
  AssertFalse('true', ZbSuccessMeansFailure('{"success":true}'));
  AssertFalse('no success', ZbSuccessMeansFailure('{"message":"x"}'));
  AssertFalse('not an object', ZbSuccessMeansFailure('[{"success":false}]'));
  AssertFalse('empty', ZbSuccessMeansFailure(''));
  try
    UseDefaultUrls;
    { On the wire: the top-level false raises. }
    ZBMockResponse(200, NESTED_FIRST, 'application/json');
    AssertEquals('Http Error: File cannot be found.', MockedGetMessage);
    { ... and a nested false beside a top-level true does not. }
    ZBMockResponse(200, '{"meta":{"success":false},"success":true,"Credits":"5"}', 'application/json');
    AssertEquals('(no exception)', MockedGetMessage);
  finally
    UseDefaultUrls;
  end;
end;

procedure TTestOffline.TestTheMultipartMockSetsUrlCalledOnTheResult;
const
  URL = 'https://bulkapi.zerobounce.net/v2/sendfile';
var
  Form: TStringList;
  Response: TZbRequestResponse;
begin
  Form := TStringList.Create;
  try
    UseDefaultUrls;
    Form.Add('a=b');
    ZBMockResponse(200, '{"success":true}', 'application/json');
    Response := ZBPostRequest(URL, Form, 'x,y');
    AssertEquals('result', URL, Response.UrlCalled);
    AssertEquals('mock', URL, ZbResponseMock.UrlCalled);
  finally
    Form.Free;
    UseDefaultUrls;
  end;
end;

type
  { What a sweep expects of one call: E is what it raised, nil if it returned. }
  TSweepCheck = procedure(const Name: String; E: Exception);

var
  { The functions the last sweep called, by name without the overload label. }
  SweepNames: TStringList;
  { The same, once per overload the sweep called: a label starting with '#'
    calls an overload already listed, with other arguments. }
  SweepOverloads: TStringList;
  { Every call the check did not accept, with why. }
  SweepMissed: String;

{ Calls every public request function once, overloads included, and hands
  each outcome to Check. TestEveryPublicRequestFunctionIsInTheSweep keeps the
  list complete against the units' interfaces. }
procedure SweepEveryPublicCall(Check: TSweepCheck);
var
  Params: TZbBulkParams;
  Finder: TZbEmailFinderSendFileOptions;
  S3: TZbValidateS3FileOptions;
  Score: TZbScoreS3FileOptions;
  Job: TZbBulkFileJobOptions;
  Emails: array[0..0] of TZbEmailAndIp;
  Warmup: TZbWarmupAddSendingAccountOptions;
  Form: TStringList;
  Url: String;
  DaysText: String;

  procedure Expect(const Name: String; E: Exception);
  var
    Base, OverloadLabel: String;
  begin
    Base := Name;
    OverloadLabel := '';
    if Pos('(', Base) > 0 then
    begin
      OverloadLabel := Copy(Base, Pos('(', Base) + 1, MaxInt);
      Base := Copy(Base, 1, Pos('(', Base) - 1);
    end;
    if SweepNames.IndexOf(Base) < 0 then
      SweepNames.Add(Base);
    if Copy(OverloadLabel, 1, 1) <> '#' then
      SweepOverloads.Add(Base);
    Check(Name, E);
  end;

begin
  SweepNames.Clear;
  SweepOverloads.Clear;
  SweepMissed := '';
  FillChar(Params, SizeOf(Params), 0);
  Params.EmailAddressColumn := 1;
  FillChar(Finder, SizeOf(Finder), 0);
  Finder.FirstNameColumn := 2;
  FillChar(S3, SizeOf(S3), 0);
  S3.FileName := 'f.csv';
  S3.ReturnUrl := 'https://example.com/done';
  FillChar(Score, SizeOf(Score), 0);
  Score.FileName := 'f.csv';
  Score.ReturnUrl := 'https://example.com/done';
  Job := ZbDefaultBulkFileJobOptions;
  Job.FileName := 'f.csv';
  Job.ReturnUrl := 'https://example.com/done';
  Emails[0].Email := 'a@example.com';
  Emails[0].Ip := '';
  Warmup := ZbWarmupDefaultAddSendingAccountOptions;
  Warmup.EngagementRuleIdSpecified := True;
  Warmup.EngagementRuleId := 2;
  Form := TStringList.Create;
  try
    { ZbGeneric }
    try ZbGetCredits; Expect('ZbGetCredits', nil); except on E: Exception do Expect('ZbGetCredits', E); end;
    try ZbGetApiUsage; Expect('ZbGetApiUsage', nil); except on E: Exception do Expect('ZbGetApiUsage', E); end;
    try ZbGetApiUsage(EncodeDate(2024, 1, 1), EncodeDate(2024, 1, 2)); Expect('ZbGetApiUsage(dates)', nil); except on E: Exception do Expect('ZbGetApiUsage(dates)', E); end;
    try ZbActivityData('a@example.com'); Expect('ZbActivityData', nil); except on E: Exception do Expect('ZbActivityData', E); end;
    try ZbActivityData('a@example.com', DaysText); Expect('ZbActivityData', nil); except on E: Exception do Expect('ZbActivityData', E); end;
    try ZbScoreEmail('a@example.com'); Expect('ZbScoreEmail', nil); except on E: Exception do Expect('ZbScoreEmail', E); end;
    try ZbScoreEmailPost('a@example.com'); Expect('ZbScoreEmailPost', nil); except on E: Exception do Expect('ZbScoreEmailPost', E); end;
    try ZbFindEmailByDomain('example.com', 'Ada', 'B', 'Lovelace'); Expect('ZbFindEmailByDomain', nil); except on E: Exception do Expect('ZbFindEmailByDomain', E); end;
    try ZbFindEmailByCompanyName('Example', 'Ada', 'B', 'Lovelace'); Expect('ZbFindEmailByCompanyName', nil); except on E: Exception do Expect('ZbFindEmailByCompanyName', E); end;
    try ZbDomainSearchByDomain('example.com'); Expect('ZbDomainSearchByDomain', nil); except on E: Exception do Expect('ZbDomainSearchByDomain', E); end;
    try ZbDomainSearchByCompanyName('Example'); Expect('ZbDomainSearchByCompanyName', nil); except on E: Exception do Expect('ZbDomainSearchByCompanyName', E); end;
    {$WARN SYMBOL_DEPRECATED OFF}
    try ZbFindEmail('example.com', 'Ada', 'B', 'Lovelace'); Expect('ZbFindEmail', nil); except on E: Exception do Expect('ZbFindEmail', E); end;
    try ZbFindEmail('example.com', 'Ada', 'Lovelace'); Expect('ZbFindEmail(3)', nil); except on E: Exception do Expect('ZbFindEmail(3)', E); end;
    try ZbDomainSearch('example.com'); Expect('ZbDomainSearch', nil); except on E: Exception do Expect('ZbDomainSearch', E); end;
    {$WARN SYMBOL_DEPRECATED ON}
    { ZbValidation }
    try ZbValidateEmail('a@example.com'); Expect('ZbValidateEmail', nil); except on E: Exception do Expect('ZbValidateEmail', E); end;
    try CallTransport(tpFormPost); Expect('ZbValidateEmail(UsePost)', nil); except on E: Exception do Expect('ZbValidateEmail(UsePost)', E); end;
    try ZbBatchValidateEmails(Emails); Expect('ZbBatchValidateEmails', nil); except on E: Exception do Expect('ZbBatchValidateEmails', E); end;
    { ZbBulk }
    try ZbBulkValidationFileSubmit('email', Params); Expect('ZbBulkValidationFileSubmit', nil); except on E: Exception do Expect('ZbBulkValidationFileSubmit', E); end;
    try ZbBulkValidationFileStatusCheck('fid'); Expect('ZbBulkValidationFileStatusCheck', nil); except on E: Exception do Expect('ZbBulkValidationFileStatusCheck', E); end;
    try ZbBulkValidationResultFetch('fid'); Expect('ZbBulkValidationResultFetch', nil); except on E: Exception do Expect('ZbBulkValidationResultFetch', E); end;
    try ZbBulkValidationResultDelete('fid'); Expect('ZbBulkValidationResultDelete', nil); except on E: Exception do Expect('ZbBulkValidationResultDelete', E); end;
    try ZbAiScoringFileSubmit('email', Params); Expect('ZbAiScoringFileSubmit', nil); except on E: Exception do Expect('ZbAiScoringFileSubmit', E); end;
    try ZbAiScoringFileStatusCheck('fid'); Expect('ZbAiScoringFileStatusCheck', nil); except on E: Exception do Expect('ZbAiScoringFileStatusCheck', E); end;
    try ZbAiScoringResultFetch('fid'); Expect('ZbAiScoringResultFetch', nil); except on E: Exception do Expect('ZbAiScoringResultFetch', E); end;
    try ZbAiScoringResultDelete('fid'); Expect('ZbAiScoringResultDelete', nil); except on E: Exception do Expect('ZbAiScoringResultDelete', E); end;
    { ZbPriority3 }
    try ZbSendEmailFinderFile('a', 1, @Finder); Expect('ZbSendEmailFinderFile', nil); except on E: Exception do Expect('ZbSendEmailFinderFile', E); end;
    try ZbEmailFinderFileStatus('fid'); Expect('ZbEmailFinderFileStatus', nil); except on E: Exception do Expect('ZbEmailFinderFileStatus', E); end;
    try ZbEmailFinderResultFetch('fid'); Expect('ZbEmailFinderResultFetch', nil); except on E: Exception do Expect('ZbEmailFinderResultFetch', E); end;
    try ZbEmailFinderResultDelete('fid'); Expect('ZbEmailFinderResultDelete', nil); except on E: Exception do Expect('ZbEmailFinderResultDelete', E); end;
    try ZbSendDomainSearchFile('a', 1, nil); Expect('ZbSendDomainSearchFile', nil); except on E: Exception do Expect('ZbSendDomainSearchFile', E); end;
    try ZbDomainSearchFileStatus('fid'); Expect('ZbDomainSearchFileStatus', nil); except on E: Exception do Expect('ZbDomainSearchFileStatus', E); end;
    try ZbDomainSearchResultFetch('fid'); Expect('ZbDomainSearchResultFetch', nil); except on E: Exception do Expect('ZbDomainSearchResultFetch', E); end;
    try ZbDomainSearchResultDelete('fid'); Expect('ZbDomainSearchResultDelete', nil); except on E: Exception do Expect('ZbDomainSearchResultDelete', E); end;
    try ZbSendListEvaluatorFile('a', 1); Expect('ZbSendListEvaluatorFile', nil); except on E: Exception do Expect('ZbSendListEvaluatorFile', E); end;
    try ZbGetListEvaluatorResult('fid'); Expect('ZbGetListEvaluatorResult', nil); except on E: Exception do Expect('ZbGetListEvaluatorResult', E); end;
    try ZbSendEvaluatedFile('fid'); Expect('ZbSendEvaluatedFile', nil); except on E: Exception do Expect('ZbSendEvaluatedFile', E); end;
    try ZbAddFilter('allow', 'email', 'a@example.com'); Expect('ZbAddFilter', nil); except on E: Exception do Expect('ZbAddFilter', E); end;
    try ZbListFilters(False); Expect('ZbListFilters(GET)', nil); except on E: Exception do Expect('ZbListFilters(GET)', E); end;
    try ZbListFilters(True); Expect('ZbListFilters(#POST)', nil); except on E: Exception do Expect('ZbListFilters(#POST)', E); end;
    try ZbDeleteFilter('allow', 'email', 'a@example.com'); Expect('ZbDeleteFilter', nil); except on E: Exception do Expect('ZbDeleteFilter', E); end;
    try ZbListS3Files('bucket', ''); Expect('ZbListS3Files', nil); except on E: Exception do Expect('ZbListS3Files', E); end;
    try ZbValidateS3File(S3); Expect('ZbValidateS3File', nil); except on E: Exception do Expect('ZbValidateS3File', E); end;
    try ZbScoreS3File(Score); Expect('ZbScoreS3File', nil); except on E: Exception do Expect('ZbScoreS3File', E); end;
    try ZbExportS3File('fid', ''); Expect('ZbExportS3File', nil); except on E: Exception do Expect('ZbExportS3File', E); end;
    try ZbEmailFinderS3File(Job); Expect('ZbEmailFinderS3File', nil); except on E: Exception do Expect('ZbEmailFinderS3File', E); end;
    try ZbDomainSearchS3File(Job); Expect('ZbDomainSearchS3File', nil); except on E: Exception do Expect('ZbDomainSearchS3File', E); end;
    try ZbValidateSFTPFile(Job); Expect('ZbValidateSFTPFile', nil); except on E: Exception do Expect('ZbValidateSFTPFile', E); end;
    try ZbScoreSFTPFile(Job); Expect('ZbScoreSFTPFile', nil); except on E: Exception do Expect('ZbScoreSFTPFile', E); end;
    try ZbEmailFinderSFTPFile(Job); Expect('ZbEmailFinderSFTPFile', nil); except on E: Exception do Expect('ZbEmailFinderSFTPFile', E); end;
    try ZbDomainSearchSFTPFile(Job); Expect('ZbDomainSearchSFTPFile', nil); except on E: Exception do Expect('ZbDomainSearchSFTPFile', E); end;
    try ZbExportSFTPFile('fid', ''); Expect('ZbExportSFTPFile', nil); except on E: Exception do Expect('ZbExportSFTPFile', E); end;
    try ZbInboxPlacementProviders; Expect('ZbInboxPlacementProviders', nil); except on E: Exception do Expect('ZbInboxPlacementProviders', E); end;
    try ZbInboxPlacementTestTypes; Expect('ZbInboxPlacementTestTypes', nil); except on E: Exception do Expect('ZbInboxPlacementTestTypes', E); end;
    try ZbCreateInboxPlacementTest('Launch', nil); Expect('ZbCreateInboxPlacementTest', nil); except on E: Exception do Expect('ZbCreateInboxPlacementTest', E); end;
    try ZbInboxPlacementTest('tid'); Expect('ZbInboxPlacementTest', nil); except on E: Exception do Expect('ZbInboxPlacementTest', E); end;
    try ZbListInboxPlacementTests(nil); Expect('ZbListInboxPlacementTests', nil); except on E: Exception do Expect('ZbListInboxPlacementTests', E); end;
    try ZbDeleteInboxPlacementTest('tid'); Expect('ZbDeleteInboxPlacementTest', nil); except on E: Exception do Expect('ZbDeleteInboxPlacementTest', E); end;
    try ZbInboxPlacementWebhook; Expect('ZbInboxPlacementWebhook', nil); except on E: Exception do Expect('ZbInboxPlacementWebhook', E); end;
    try ZbSetInboxPlacementWebhook('https://example.com/ipt'); Expect('ZbSetInboxPlacementWebhook', nil); except on E: Exception do Expect('ZbSetInboxPlacementWebhook', E); end;
    { ZbWarmup }
    try ZbWarmupListSendingAccounts; Expect('ZbWarmupListSendingAccounts', nil); except on E: Exception do Expect('ZbWarmupListSendingAccounts', E); end;
    try ZbWarmupGetSendingAccount('s@example.com'); Expect('ZbWarmupGetSendingAccount', nil); except on E: Exception do Expect('ZbWarmupGetSendingAccount', E); end;
    try ZbWarmupAddSendingAccount('s@example.com', ZB_WARMUP_SELF_MANAGED, @Warmup); Expect('ZbWarmupAddSendingAccount', nil); except on E: Exception do Expect('ZbWarmupAddSendingAccount', E); end;
    try ZbWarmupUpdateSendingAccount('s@example.com', 1, 4, True); Expect('ZbWarmupUpdateSendingAccount', nil); except on E: Exception do Expect('ZbWarmupUpdateSendingAccount', E); end;
    try ZbWarmupDeleteSendingAccount('s@example.com'); Expect('ZbWarmupDeleteSendingAccount', nil); except on E: Exception do Expect('ZbWarmupDeleteSendingAccount', E); end;
    try ZbWarmupChangeFromAddress('old@example.com', 'new@example.com'); Expect('ZbWarmupChangeFromAddress', nil); except on E: Exception do Expect('ZbWarmupChangeFromAddress', E); end;
    try ZbWarmupListFromAddresses(nil); Expect('ZbWarmupListFromAddresses', nil); except on E: Exception do Expect('ZbWarmupListFromAddresses', E); end;
    try ZbWarmupGetEngagementRules; Expect('ZbWarmupGetEngagementRules', nil); except on E: Exception do Expect('ZbWarmupGetEngagementRules', E); end;
    try ZbWarmupSetEngagementRule('s@example.com', 3); Expect('ZbWarmupSetEngagementRule', nil); except on E: Exception do Expect('ZbWarmupSetEngagementRule', E); end;
    try ZbWarmupGetCustomEngagement('s@example.com'); Expect('ZbWarmupGetCustomEngagement', nil); except on E: Exception do Expect('ZbWarmupGetCustomEngagement', E); end;
    try ZbWarmupCreateCustomEngagement('s@example.com', 10, 20, 30); Expect('ZbWarmupCreateCustomEngagement', nil); except on E: Exception do Expect('ZbWarmupCreateCustomEngagement', E); end;
    try ZbWarmupUpdateCustomEngagement('s@example.com', 10, 20, 30); Expect('ZbWarmupUpdateCustomEngagement', nil); except on E: Exception do Expect('ZbWarmupUpdateCustomEngagement', E); end;
    try ZbWarmupDeleteCustomEngagement('s@example.com', 2); Expect('ZbWarmupDeleteCustomEngagement', nil); except on E: Exception do Expect('ZbWarmupDeleteCustomEngagement', E); end;
    try ZbWarmupGetSeeds; Expect('ZbWarmupGetSeeds', nil); except on E: Exception do Expect('ZbWarmupGetSeeds', E); end;
    try ZbWarmupDownloadSeeds; Expect('ZbWarmupDownloadSeeds', nil); except on E: Exception do Expect('ZbWarmupDownloadSeeds', E); end;
    try ZbWarmupGetSeedCount; Expect('ZbWarmupGetSeedCount', nil); except on E: Exception do Expect('ZbWarmupGetSeedCount', E); end;
    try ZbWarmupGetProgressToday; Expect('ZbWarmupGetProgressToday', nil); except on E: Exception do Expect('ZbWarmupGetProgressToday', E); end;
    try ZbWarmupGetSentToday; Expect('ZbWarmupGetSentToday', nil); except on E: Exception do Expect('ZbWarmupGetSentToday', E); end;
    try ZbWarmupGetEmailsPerDay; Expect('ZbWarmupGetEmailsPerDay', nil); except on E: Exception do Expect('ZbWarmupGetEmailsPerDay', E); end;
    try ZbWarmupGetStatistics('s@example.com'); Expect('ZbWarmupGetStatistics', nil); except on E: Exception do Expect('ZbWarmupGetStatistics', E); end;
    try ZbWarmupGetStatisticsPerDay('s@example.com', '2026-10-01', '2026-10-07'); Expect('ZbWarmupGetStatisticsPerDay', nil); except on E: Exception do Expect('ZbWarmupGetStatisticsPerDay', E); end;
    try ZbWarmupGetStatisticsDetailed('s@example.com'); Expect('ZbWarmupGetStatisticsDetailed', nil); except on E: Exception do Expect('ZbWarmupGetStatisticsDetailed', E); end;
    try ZbWarmupDownloadStatistics('s@example.com'); Expect('ZbWarmupDownloadStatistics', nil); except on E: Exception do Expect('ZbWarmupDownloadStatistics', E); end;
    try ZbWarmupGetFromAddressStatistics('s@example.com'); Expect('ZbWarmupGetFromAddressStatistics', nil); except on E: Exception do Expect('ZbWarmupGetFromAddressStatistics', E); end;
    try ZbWarmupCheckDomainDmarc('s@example.com'); Expect('ZbWarmupCheckDomainDmarc', nil); except on E: Exception do Expect('ZbWarmupCheckDomainDmarc', E); end;
    try ZbWarmupTestSmtpConfiguration('s@example.com', 's@example.com', 'pw', 'smtp.example.com', 587); Expect('ZbWarmupTestSmtpConfiguration', nil); except on E: Exception do Expect('ZbWarmupTestSmtpConfiguration', E); end;
    { ZbGeneric overloads }
    try ZbFindEmailByDomain('example.com', 'Ada', 'Lovelace'); Expect('ZbFindEmailByDomain(3)', nil); except on E: Exception do Expect('ZbFindEmailByDomain(3)', E); end;
    try ZbFindEmailByDomain('example.com', 'Ada'); Expect('ZbFindEmailByDomain(2)', nil); except on E: Exception do Expect('ZbFindEmailByDomain(2)', E); end;
    try ZbFindEmailByCompanyName('Example', 'Ada', 'Lovelace'); Expect('ZbFindEmailByCompanyName(3)', nil); except on E: Exception do Expect('ZbFindEmailByCompanyName(3)', E); end;
    try ZbFindEmailByCompanyName('Example', 'Ada'); Expect('ZbFindEmailByCompanyName(2)', nil); except on E: Exception do Expect('ZbFindEmailByCompanyName(2)', E); end;
    { ZbValidation overloads }
    try ZbValidateEmail('a@example.com', '1.2.3.4'); Expect('ZbValidateEmail(ip)', nil); except on E: Exception do Expect('ZbValidateEmail(ip)', E); end;
    try ZbBatchValidateEmails(['a@example.com']); Expect('ZbBatchValidateEmails(strings)', nil); except on E: Exception do Expect('ZbBatchValidateEmails(strings)', E); end;
    try ZbBatchValidateEmails(Emails, ZbDefaultValidateOptions); Expect('ZbBatchValidateEmails(options)', nil); except on E: Exception do Expect('ZbBatchValidateEmails(options)', E); end;
    { ZbWarmup overloads }
    try ZbWarmupDownloadSeeds(''); Expect('ZbWarmupDownloadSeeds(path)', nil); except on E: Exception do Expect('ZbWarmupDownloadSeeds(path)', E); end;
    try ZbWarmupDownloadStatistics('s@example.com', ''); Expect('ZbWarmupDownloadStatistics(path)', nil); except on E: Exception do Expect('ZbWarmupDownloadStatistics(path)', E); end;
    try ZbWarmupCheckDomainDmarc('s@example.com', 'sel'); Expect('ZbWarmupCheckDomainDmarc(selector)', nil); except on E: Exception do Expect('ZbWarmupCheckDomainDmarc(selector)', E); end;
    { ZbUtility: the transports themselves, on the main base URL. }
    Url := ZbBaseUrl(ZbApiBaseURL) + '/getcredits?api_key=' + EncodeParam(ZbApiKey);
    try ZBGetRequest(Url); Expect('ZBGetRequest', nil); except on E: Exception do Expect('ZBGetRequest', E); end;
    try ZBPostRequest(Url, '{}'); Expect('ZBPostRequest(json)', nil); except on E: Exception do Expect('ZBPostRequest(json)', E); end;
    try ZBFormPostRequest(Url, 'a=b'); Expect('ZBFormPostRequest', nil); except on E: Exception do Expect('ZBFormPostRequest', E); end;
    try ZBPostRequest(Url, Form, 'email'); Expect('ZBPostRequest(multipart)', nil); except on E: Exception do Expect('ZBPostRequest(multipart)', E); end;
    try ZBSendRequest('PUT', Url, '{}', JSON_CONTENT_TYPE); Expect('ZBSendRequest', nil); except on E: Exception do Expect('ZBSendRequest', E); end;
    try ZBSendRequestWithHeader('DELETE', Url, '', '', 'X-Test', 'x'); Expect('ZBSendRequestWithHeader', nil); except on E: Exception do Expect('ZBSendRequestWithHeader', E); end;
    try ZBSendForeignKeyRequest('GET', Url, '', '', 'API-Key', 'x'); Expect('ZBSendForeignKeyRequest', nil); except on E: Exception do Expect('ZBSendForeignKeyRequest', E); end;
  finally
    Form.Free;
  end;
end;

procedure ExpectHttpsRefusal(const Name: String; E: Exception);
begin
  if (E = nil) or not (E is ZbException) or (Pos('https://', E.Message) = 0) then
  begin
    if E <> nil then
      SweepMissed := SweepMissed + Name + ' (' + E.Message + '); '
    else
      SweepMissed := SweepMissed + Name + ' (sent); ';
  end;
end;

procedure TTestOffline.TestEveryRequestFunctionRefusesPlainHttp;
begin
  { Every base URL is plain http on a real host. The mock would answer any
    request that got past the URL check, so a function that skips the check
    shows up as "sent". }
  ZBInitialize('mock_api_key');
  ZbWarmupInitialize('mock_warmup_key');
  ZbApiBaseURL := 'http://api.zerobounce.net/v2';
  BULK_URI := 'http://bulkapi.zerobounce.net/v2';
  ZbBulkRootURL := 'http://bulkapi.zerobounce.net';
  ZbListEvaluatorURL := 'http://bulkapi.zerobounce.net/v2/listevaluator';
  ZbInboxPlacementURL := 'http://bulkapi.zerobounce.net/api/ipt';
  ZbWarmupBaseURL := 'http://warmup-api.zerobounce.net';
  ZBMockResponse(200, '{"success":true,"message":"ok","file_id":"fid","Credits":"7"}', 'application/octet-stream');
  try
    SweepEveryPublicCall(@ExpectHttpsRefusal);
  finally
    UseDefaultUrls;
  end;
  AssertEquals('functions that did not refuse plain http', '', SweepMissed);
end;

procedure TTestOffline.TestBaseUrlsWithATrailingSlash;
var
  Failures: String;

  procedure Check(const Name: String);
  var
    Url: String;
  begin
    Url := ZbResponseMock.UrlCalled;
    if Url = '' then
      Failures := Failures + Name + ': nothing sent; '
    else if Pos('//', Copy(Url, Pos('://', Url) + 3, MaxInt)) > 0 then
      Failures := Failures + Name + ': ' + Url + '; ';
    ZbResponseMock.UrlCalled := '';
  end;

begin
  { Every base URL is a plain variable a caller can set. A trailing slash on
    any of them must not turn into '//' in the request path. }
  Failures := '';
  ZBInitialize('mock_api_key');
  ZbWarmupInitialize('mock_warmup_key');
  ZbApiBaseURL := 'https://api.zerobounce.net/v2/';
  BULK_URI := 'https://bulkapi.zerobounce.net/v2//';
  ZbBulkRootURL := 'https://bulkapi.zerobounce.net/';
  ZbListEvaluatorURL := 'https://bulkapi.zerobounce.net/v2/listevaluator/';
  ZbInboxPlacementURL := 'https://bulkapi.zerobounce.net/api/ipt/';
  ZbWarmupBaseURL := 'https://warmup-api.zerobounce.net/';
  ZBMockResponse(200, '{"success":true,"message":"ok","file_id":"fid","Credits":"7","ok":true}');
  ZbResponseMock.UrlCalled := '';
  try
    { Only the URL matters here; the answer may not parse as each result. }
    try ZbGetCredits; except end; Check('ZbApiBaseURL');
    try ZbBulkValidationResultDelete('fid'); except end; Check('BULK_URI');
    try ZbEmailFinderResultDelete('fid'); except end; Check('ZbBulkRootURL');
    try ZbGetListEvaluatorResult('fid'); except end; Check('ZbListEvaluatorURL');
    try ZbSendEvaluatedFile('fid'); except end; Check('ZbListEvaluatorURL (send-evaluated-file)');
    try ZbInboxPlacementProviders; except end; Check('ZbInboxPlacementURL');
    try ZbWarmupGetSeedCount; except end; Check('ZbWarmupBaseURL');
  finally
    UseDefaultUrls;
  end;
  AssertEquals('requests built with a double slash', '', Failures);
end;

procedure TTestOffline.TestAJsonAnswerCutShortIsAnErrorOnEveryTransport;
var
  Transport: TTransport;
  Key, Missed: String;
begin
  { The server sends a whole, parsable answer, but promised 500 bytes more and
    closes the connection. The JSON POST, form POST and multipart transports
    used to return what arrived as the result. }
  EnsureStub;
  Missed := '';
  try
    for Transport := Low(TTransport) to High(TTransport) do
    begin
      Key := 'cutjson-' + IntToStr(Ord(Transport));
      UseStub(Key);
      try
        CallTransport(Transport);
        Missed := Missed + TRANSPORT_NAMES[Transport] + ' (returned a result); ';
      except
        on E: ZbException do
          if (Pos('cut short', E.Message) = 0) or (E.StatusCode <> 0) or (Pos(Key, E.Message) > 0) then
            Missed := Missed + Format('%s (status %d: %s); ', [TRANSPORT_NAMES[Transport], E.StatusCode, E.Message]);
      end;
    end;
  finally
    ClearRecorded;
    UseDefaultUrls;
  end;
  { Each transport raises "cut short", with status 0 and without the key. }
  AssertEquals('transports that accepted an answer cut short', '', Missed);
end;

{ A loopback port with nothing listening: bound, read back, closed. }
function ClosedPort: Integer;
var
  Sock: LongInt;
  Addr: sockaddr_in;
  NameLen: TSockLen;
begin
  Sock := fpSocket(AF_INET, SOCK_STREAM, 0);
  Addr := Default(sockaddr_in);
  Addr.sin_family := AF_INET;
  Addr.sin_port := htons(0);
  Addr.sin_addr.s_addr := htonl($7F000001);
  fpBind(Sock, @Addr, SizeOf(Addr));
  NameLen := SizeOf(Addr);
  fpGetSockName(Sock, @Addr, @NameLen);
  Result := NToHS(Addr.sin_port);
  CloseSocket(Sock);
end;

procedure TTestOffline.TestARefusedUploadCarriesNoStatus;
var
  Params: TZbBulkParams;
  Form: TStringList;
  Response: TZbRequestResponse;
  Url: String;
  Attempt: Integer;
  Raised: Boolean;
begin
  { No HTTP answer means no status: 0, as for every other transport error,
    not whatever happened to be in memory. }
  FillChar(Params, SizeOf(Params), 0);
  Params.EmailAddressColumn := 1;
  Form := TStringList.Create;
  try
    for Attempt := 1 to 3 do
    begin
      UseStub('refused-key');
      Url := Format('http://127.0.0.1:%d', [ClosedPort]);
      BULK_URI := Url + '/v2';
      Raised := False;
      try
        ZbBulkValidationFileSubmit('email' + LineEnding + 'a@example.com' + LineEnding, Params);
      except
        on E: ZbException do
        begin
          Raised := True;
          AssertEquals('ZbBulkValidationFileSubmit: ' + E.Message, 0, E.StatusCode);
          AssertTrue('leaked the key: ' + E.Message, Pos('refused-key', E.Message) = 0);
        end;
      end;
      AssertTrue('a refused upload should raise', Raised);

      { The same, where the result variable already holds an answer. }
      Response := Default(TZbRequestResponse);
      Response.StatusCode := 200 + Attempt;
      Raised := False;
      try
        Response := ZBPostRequest(Url + '/v2/sendfile', Form, 'email');
      except
        on E: ZbException do
        begin
          Raised := True;
          AssertEquals('ZBPostRequest(multipart): ' + E.Message, 0, E.StatusCode);
        end;
      end;
      AssertTrue('a refused multipart POST should raise', Raised);
    end;
  finally
    Form.Free;
    UseDefaultUrls;
  end;
end;

procedure TTestOffline.TestAWarmupTransportErrorIsRedacted;
const
  KEY = 'badstatus-warmup';
var
  Raised: Boolean;
begin
  { fphttpclient raises its own exception, quoting the status line, which
    here carries the key. Warmup turns it into a ZbException without it. }
  EnsureStub;
  UseStub(KEY);
  Raised := False;
  try
    try
      ZbWarmupGetSeeds;
    except
      on E: Exception do
      begin
        Raised := True;
        AssertTrue('not a ZbException: ' + E.ClassName, E is ZbException);
        AssertTrue('the key leaked: ' + E.Message, Pos(KEY, E.Message) = 0);
        AssertTrue(E.Message, Pos('REDACTED', E.Message) > 0);
      end;
    end;
    AssertTrue('a bad status line should raise', Raised);
  finally
    ClearRecorded;
    UseDefaultUrls;
  end;
end;

const
  REFUSED_KEY = 'refusedsweepkey';
  REFUSED_WARMUP_KEY = 'refusedsweepwarmupkey';

var
  RefusedPort: Integer;

procedure ExpectRefusedAsZbException(const Name: String; E: Exception);
begin
  if E = nil then
    SweepMissed := SweepMissed + Name + ' (returned); '
  else if not (E is ZbException) then
    SweepMissed := SweepMissed + Format('%s (%s: %s); ', [Name, E.ClassName, E.Message])
  else if ZbException(E).StatusCode <> 0 then
    SweepMissed := SweepMissed + Format('%s (status %d: %s); ', [Name, ZbException(E).StatusCode, E.Message])
  else if (Pos(REFUSED_KEY, E.Message) > 0) or (Pos(REFUSED_KEY, ZbException(E).Payload) > 0) then
    SweepMissed := SweepMissed + Name + ' (the key leaked: ' + E.Message + '); '
  else if Pos(IntToStr(RefusedPort), E.Message) = 0 then
    { The network library's own message names the address it could not
      reach; anything else did not come from the refused connection. }
    SweepMissed := SweepMissed + Name + ' (not the connection error: ' + E.Message + '); ';
end;

procedure TTestOffline.TestEveryPublicCallRaisesZbExceptionWhenRefused;
var
  Base: String;
begin
  { Nothing listens on the port, so every request fails before any HTTP
    answer. The README promises a ZbException; GET, the JSON and form POSTs
    and ZBSendRequest let fphttpclient's ESocketError through, with no
    StatusCode, while uploads and Warmup wrapped it. }
  ZBInitialize(REFUSED_KEY);
  ZbWarmupInitialize(REFUSED_WARMUP_KEY);
  RefusedPort := ClosedPort;
  Base := Format('http://127.0.0.1:%d', [RefusedPort]);
  ZbApiBaseURL := Base + '/v2';
  BULK_URI := Base + '/v2';
  ZbBulkRootURL := Base;
  ZbListEvaluatorURL := Base + '/v2/listevaluator';
  ZbInboxPlacementURL := Base + '/api/ipt';
  ZbWarmupBaseURL := Base;
  ZbResponseMock := cDefaultMock;
  try
    SweepEveryPublicCall(@ExpectRefusedAsZbException);
  finally
    UseDefaultUrls;
  end;
  AssertEquals('calls that did not raise ZbException (StatusCode 0, key masked)', '', SweepMissed);
end;

procedure TTestOffline.TestAProtocolErrorIsAZbExceptionWithoutTheKey;
var
  Transport: TTransport;
  Key, Missed: String;
begin
  { The status line carries the key, and fphttpclient quotes it in its own
    exception. Every transport raises a ZbException with StatusCode 0 and the
    key masked in that text. }
  EnsureStub;
  Missed := '';
  try
    for Transport := Low(TTransport) to High(TTransport) do
    begin
      Key := 'badstatus-' + IntToStr(Ord(Transport));
      UseStub(Key);
      try
        CallTransport(Transport);
        Missed := Missed + TRANSPORT_NAMES[Transport] + ' (returned a result); ';
      except
        on E: Exception do
          if not (E is ZbException) then
            Missed := Missed + Format('%s (%s); ', [TRANSPORT_NAMES[Transport], E.ClassName])
          else if (ZbException(E).StatusCode <> 0) or (Pos(Key, E.Message) > 0) or
                  (Pos('REDACTED', E.Message) = 0) then
            Missed := Missed + Format('%s (status %d: %s); ',
              [TRANSPORT_NAMES[Transport], ZbException(E).StatusCode, E.Message]);
      end;
    end;
  finally
    ClearRecorded;
    UseDefaultUrls;
  end;
  AssertEquals('transports whose protocol error was not a ZbException without the key', '', Missed);
end;

procedure IgnoreOutcome(const Name: String; E: Exception);
begin
end;

{ The routines a unit's interface declares, outside class and record
  declarations, by name, once per overload. }
procedure AddInterfaceRoutines(const FileName: String; Names: TStrings);
var
  Text, Clean, Line, Lower, Name: String;
  Lines: TStringList;
  I, J, Depth: Integer;
  InType: Boolean;
begin
  Lines := TStringList.Create;
  try
    Lines.LoadFromFile(FileName);
    Text := Lines.Text;
  finally
    Lines.Free;
  end;
  { Comments and directives can hold anything, so they go first. }
  Clean := '';
  I := 1;
  while I <= Length(Text) do
  begin
    if Text[I] = '{' then
    begin
      while (I <= Length(Text)) and (Text[I] <> '}') do
        Inc(I);
      Inc(I);
    end
    else if (Text[I] = '(') and (I < Length(Text)) and (Text[I + 1] = '*') then
    begin
      J := Pos('*)', Copy(Text, I + 2, MaxInt));
      if J = 0 then
        Break;
      I := I + 2 + J + 1;
    end
    else if (Text[I] = '/') and (I < Length(Text)) and (Text[I + 1] = '/') then
    begin
      while (I <= Length(Text)) and (Text[I] <> #10) do
        Inc(I);
    end
    else
    begin
      Clean := Clean + Text[I];
      Inc(I);
    end;
  end;
  Lines := TStringList.Create;
  try
    Lines.Text := Clean;
    Depth := 0;
    InType := False;
    for I := 0 to Lines.Count - 1 do
    begin
      Lower := LowerCase(Trim(Lines[I]));
      if Lower = 'interface' then
        Depth := 1
      else if Lower = 'implementation' then
        Break
      else if Depth = 0 then
        Continue
      else if InType then
      begin
        if (Lower = 'end;') or (Copy(Lower, 1, 4) = 'end;') then
          InType := False;
      end
      else if ((Pos('= class', Lower) > 0) or (Pos('= record', Lower) > 0) or
               (Pos('= packed record', Lower) > 0)) and (Lower[Length(Lower)] <> ';') then
        InType := True
      else if (Copy(Lower, 1, 9) = 'function ') or (Copy(Lower, 1, 10) = 'procedure ') then
      begin
        Line := Trim(Lines[I]);
        Line := Trim(Copy(Line, Pos(' ', Line) + 1, MaxInt));
        Name := '';
        J := 1;
        while (J <= Length(Line)) and (Line[J] in ['A'..'Z', 'a'..'z', '0'..'9', '_']) do
        begin
          Name := Name + Line[J];
          Inc(J);
        end;
        { Once per declaration, so overloads are counted. }
        if Name <> '' then
          Names.Add(Name);
      end;
    end;
  finally
    Lines.Free;
  end;
end;

{ How many times Name is in List. }
function CountOf(List: TStrings; const Name: String): Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to List.Count - 1 do
    if List[I] = Name then
      Inc(Result);
end;

procedure TTestOffline.TestEveryPublicRequestFunctionIsInTheSweep;
const
  UNITS: array[0..5] of String = (
    'zbutility.pas', 'zbgeneric.pas', 'zbvalidation.pas', 'zbbulk.pas', 'zbpriority3.pas', 'zbwarmup.pas'
  );
  { Public routines that send nothing. Any other routine in these interfaces
    is a request and must be in SweepEveryPublicCall. }
  NOT_REQUESTS: array[0..37] of String = (
    'Register', 'ZBApiURLToString', 'ZBSetApiKey', 'ZBInitialize', 'ZbBaseUrl', 'EncodeParam',
    'RedactSecrets', 'ZbMaskSecret', 'ZbContentTypeIsHtml', 'ZbLastRequestTimeouts', 'ZbRegisterSecretRedactor', 'ZbCheckedApiKey', 'ZbRequireHttpsUrl', 'ZbRequireCleanUrl', 'ZbWipeString', 'ZbPathSegment', 'ZbCheckedUrl',
    'ZbBodyLooksLikeHtml', 'ZbSuccessMeansFailure', 'ZbMessageFromBody', 'EncodePathSegment',
    'ZbJsonEscape', 'ZBMockResponse', 'ZbWindowsRootCertificates', 'ZbTrustDerCertificates',
    'ZbDefaultValidateOptions', 'ZbBatchRequestBodyFromEmails', 'ZbFromDataFromFileSubmitRecord',
    'ZbDefaultBulkFileJobOptions', 'ZbWarmupInitialize', 'ZbWarmupDefaultAddSendingAccountOptions',
    'ZbWarmupDefaultListFromAddressesOptions', 'ZbContentStart', 'ZbContentTypeIsJson',
    'ZbDownloadKind', 'ZbStripPadding', 'ZbSuccessFlagOfBody', 'ZbClassifySuccess'
  );
var
  SrcDir, Missing, Overloads, Extra: String;
  Declared: TStringList;
  I: Integer;
begin
  { The CI and Docker runners build the executable in the repository root. }
  SrcDir := ExtractFilePath(ParamStr(0)) + 'src' + PathDelim;
  if not FileExists(SrcDir + UNITS[0]) then
    SrcDir := IncludeTrailingPathDelimiter(GetCurrentDir) + 'src' + PathDelim;
  AssertTrue('src/ not found beside the test runner or in the working directory',
    FileExists(SrcDir + UNITS[0]));

  Declared := TStringList.Create;
  try
    for I := Low(UNITS) to High(UNITS) do
      AddInterfaceRoutines(SrcDir + UNITS[I], Declared);
    for I := Low(NOT_REQUESTS) to High(NOT_REQUESTS) do
    begin
      AssertTrue(NOT_REQUESTS[I] + ' is no longer declared', Declared.IndexOf(NOT_REQUESTS[I]) >= 0);
      while Declared.IndexOf(NOT_REQUESTS[I]) >= 0 do
        Declared.Delete(Declared.IndexOf(NOT_REQUESTS[I]));
    end;
    AssertTrue(Format('only %d request functions found', [Declared.Count]), Declared.Count > 80);

    UseDefaultUrls;
    ZBMockResponse(200, '{"success":true,"message":"ok","file_id":"fid","Credits":"7"}', 'application/octet-stream');
    try
      SweepEveryPublicCall(@IgnoreOutcome);
    finally
      UseDefaultUrls;
    end;

    Missing := '';
    Overloads := '';
    for I := 0 to Declared.Count - 1 do
      if Declared.IndexOf(Declared[I]) = I then
      begin
        if SweepNames.IndexOf(Declared[I]) < 0 then
          Missing := Missing + Declared[I] + ' '
        else if CountOf(Declared, Declared[I]) <> CountOf(SweepOverloads, Declared[I]) then
          { An overload left out of the sweep, or one listed twice. }
          Overloads := Overloads + Format('%s (%d declared, %d swept) ',
            [Declared[I], CountOf(Declared, Declared[I]), CountOf(SweepOverloads, Declared[I])]);
      end;
    Extra := '';
    for I := 0 to SweepNames.Count - 1 do
      if Declared.IndexOf(SweepNames[I]) < 0 then
        Extra := Extra + SweepNames[I] + ' ';
  finally
    Declared.Free;
  end;
  AssertEquals('public request functions missing from SweepEveryPublicCall', '', Missing);
  AssertEquals('overloads missing from SweepEveryPublicCall', '', Overloads);
  AssertEquals('swept names that are not public request functions', '', Extra);
end;

const
  { Keys that need escaping in a URL and in JSON, so their raw, URL-encoded
    and JSON-escaped forms ('/' escaped or not) all differ. }
  LEAK_KEY = 'leak-K3y/x+y"q%z';
  LEAK_KEY_ESCAPED = 'leak-K3y%2Fx%2By%22q%25z';
  LEAK_KEY_JSON = 'leak-K3y\/x+y\"q%z';
  LEAK_KEY_JSON_PLAIN = 'leak-K3y/x+y\"q%z';
  LEAK_WARMUP_KEY = 'leak-W4rm/x+y"q%z';
  LEAK_WARMUP_KEY_ESCAPED = 'leak-W4rm%2Fx%2By%22q%25z';
  LEAK_WARMUP_KEY_JSON = 'leak-W4rm\/x+y\"q%z';
  LEAK_WARMUP_KEY_JSON_PLAIN = 'leak-W4rm/x+y\"q%z';

function HasValidationKey(const Text: String): Boolean;
begin
  Result := (Pos(LEAK_KEY, Text) > 0) or (Pos(LEAK_KEY_ESCAPED, Text) > 0) or
    (Pos(LEAK_KEY_JSON, Text) > 0) or (Pos(LEAK_KEY_JSON_PLAIN, Text) > 0);
end;

function HasWarmupKey(const Text: String): Boolean;
begin
  Result := (Pos(LEAK_WARMUP_KEY, Text) > 0) or (Pos(LEAK_WARMUP_KEY_ESCAPED, Text) > 0) or
    (Pos(LEAK_WARMUP_KEY_JSON, Text) > 0) or (Pos(LEAK_WARMUP_KEY_JSON_PLAIN, Text) > 0);
end;

var
  { The HTTP status the mocked answer of the current sweep carries. }
  SweepStatus: Integer;

procedure ExpectKeyMasked(const Name: String; E: Exception);
var
  Text: String;
begin
  if E = nil then
  begin
    SweepMissed := SweepMissed + Name + ' (returned); ';
    Exit;
  end;
  if not (E is ZbException) then
  begin
    SweepMissed := SweepMissed + Format('%s (%s: %s); ', [Name, E.ClassName, E.Message]);
    Exit;
  end;
  { Every field a caller can read. A Warmup call sends the Warmup key, every
    other call the validation key; each body quotes both. }
  Text := E.Message + ' | ' + ZbException(E).Payload;
  if HasValidationKey(Text) or ((Pos('ZbWarmup', Name) = 1) and HasWarmupKey(Text)) then
    SweepMissed := SweepMissed + Name + ' (the key leaked: ' + Text + '); '
  else if ZbException(E).StatusCode <> SweepStatus then
    SweepMissed := SweepMissed + Format('%s (status %d: %s); ', [Name, ZbException(E).StatusCode, E.Message]);
end;

procedure ExpectKeyMaskedIfRaised(const Name: String; E: Exception);
begin
  { A message-only or detail-only 200 is a result for most calls; where it is
    an error it must not carry the key either. A Warmup CSV download always
    raises: a JSON answer is not a file. }
  if E <> nil then
    ExpectKeyMasked(Name, E)
  else if Pos('ZbWarmupDownload', Name) = 1 then
    SweepMissed := SweepMissed + Name + ' (returned); ';
end;

procedure TTestOffline.TestNoErrorCarriesTheKey;
const
  { A dead-key error and "success": false on a 200, a proxy quoting the
    request URL, a JSON error, and a text one quoting the URL-encoded keys. }
  STATUSES: array[0..5] of Integer = (200, 200, 400, 400, 400, 400);
  TYPES: array[0..5] of String = ('application/json', 'application/json', 'text/plain',
    'application/json', 'text/plain', 'text/plain');
var
  Bodies: array[0..5] of String;
  I: Integer;
  Missed: String;
begin
  { Standard section 3: the key is never in an error. Every call gets each
    body; neither the message nor the Payload may carry the key it sent, raw
    or URL-encoded. }
  { JSON bodies carry the keys JSON-escaped (a JSON string cannot hold a raw
    '"'); the payload keeps them in that form. }
  Bodies[0] := '{"error":"Invalid API key ' + LEAK_KEY_JSON + ' ' + LEAK_WARMUP_KEY_JSON + '"}';
  Bodies[1] := '{"success":false,"message":"Invalid API key ' + LEAK_KEY_JSON_PLAIN + ' ' +
    LEAK_WARMUP_KEY_JSON_PLAIN + '"}';
  Bodies[2] := 'Bad Request: GET https://api.zerobounce.net/v2/validate?api_key=' + LEAK_KEY_ESCAPED +
    '&key=' + LEAK_WARMUP_KEY_ESCAPED;
  Bodies[3] := '{"error":"Bad key ' + LEAK_KEY_JSON + ' ' + LEAK_WARMUP_KEY_JSON + '"}';
  Bodies[4] := 'Rejected key ' + LEAK_KEY_ESCAPED + ' ' + LEAK_WARMUP_KEY_ESCAPED;
  { A proxy quoting the JSON it was sent, and the raw keys. }
  Bodies[5] := 'Bad Request: {"api_key":"' + LEAK_KEY_JSON + '","k":"' + LEAK_KEY_JSON_PLAIN + '","w":"' +
    LEAK_WARMUP_KEY_JSON + '","x":"' + LEAK_WARMUP_KEY_JSON_PLAIN + '"} ' + LEAK_KEY + ' ' + LEAK_WARMUP_KEY;
  Missed := '';
  try
    for I := Low(Bodies) to High(Bodies) do
    begin
      UseDefaultUrls;
      ZBInitialize(LEAK_KEY);
      ZbWarmupInitialize(LEAK_WARMUP_KEY);
      SweepStatus := STATUSES[I];
      ZBMockResponse(STATUSES[I], Bodies[I], TYPES[I]);
      SweepEveryPublicCall(@ExpectKeyMasked);
      if SweepMissed <> '' then
        Missed := Missed + Format('[body %d] %s', [I, SweepMissed]);
    end;
    { A 200 JSON body with only a message or a detail quoting both keys, as
      the Warmup API answers an unknown key. The Warmup CSV downloads raise
      on it outside the request itself. }
    Bodies[0] := '{"message":"Invalid API-Key ' + LEAK_KEY_JSON + ' ' + LEAK_WARMUP_KEY_JSON + ' ' +
      LEAK_WARMUP_KEY_ESCAPED + '"}';
    Bodies[1] := '{"detail":"Invalid API-Key ' + LEAK_KEY_JSON_PLAIN + ' ' + LEAK_WARMUP_KEY_JSON_PLAIN + ' ' +
      LEAK_WARMUP_KEY_ESCAPED + '"}';
    for I := 0 to 1 do
    begin
      UseDefaultUrls;
      ZBInitialize(LEAK_KEY);
      ZbWarmupInitialize(LEAK_WARMUP_KEY);
      SweepStatus := 200;
      ZBMockResponse(200, Bodies[I], 'application/json');
      SweepEveryPublicCall(@ExpectKeyMaskedIfRaised);
      if SweepMissed <> '' then
        Missed := Missed + Format('[200 %s-only body] %s', [Copy('messagedetail', 1 + 7 * I, 7 - I), SweepMissed]);
    end;
    { The account-level batch error is raised from the parsed result. }
    UseDefaultUrls;
    ZBInitialize(LEAK_KEY);
    ZBMockResponse(200, '{"email_batch":[],"errors":[{"email_address":"all","error":"Invalid API key ' +
      LEAK_KEY_JSON + '"}]}', 'application/json');
    try
      ZbBatchValidateEmails(['a@example.com']);
      Missed := Missed + '[batch all] returned; ';
    except
      on E: Exception do
        if HasValidationKey(E.Message) or (Pos('REDACTED', E.Message) = 0) then
          Missed := Missed + '[batch all] ' + E.Message + '; ';
    end;
  finally
    UseDefaultUrls;
  end;
  AssertEquals('calls whose error carried the key, or not the status', '', Missed);
end;

procedure ExpectEmptyBody(const Name: String; E: Exception);
begin
  if Pos('ZbWarmup', Name) = 1 then
    { The Warmup API documents an empty 200 as an empty success. }
    Exit;
  if (SweepStatus < 300) and (Name = 'ZbDeleteInboxPlacementTest') then
  begin
    { DELETE answers with an empty body: a success with an empty result. }
    if E <> nil then
      SweepMissed := SweepMissed + Format('%s (%s: %s); ', [Name, E.ClassName, E.Message]);
  end
  else if Pos('InboxPlacement', Name) > 0 then
  begin
    if E = nil then
      SweepMissed := SweepMissed + Name + ' (returned); '
    else if not (E is ZbException) or (ZbException(E).StatusCode <> SweepStatus) or
            (Pos('Empty response', E.Message) = 0) then
      SweepMissed := SweepMissed + Format('%s (%s: %s); ', [Name, E.ClassName, E.Message]);
  end
  else if (SweepStatus >= 300) and ((E = nil) or not (E is ZbException) or
          (ZbException(E).StatusCode <> SweepStatus)) then
    { An empty non-2xx is an error with its status everywhere. }
    SweepMissed := SweepMissed + Name + ' (not an error with its status); ';
end;

procedure TTestOffline.TestAnEmptyBodyIsASuccessOnlyForAnInboxPlacementDelete;
const
  STATUSES: array[0..2] of Integer = (200, 204, 404);
var
  I: Integer;
  Missed: String;
begin
  { Only a DELETE of an Inbox Placement test answers with an empty body. An
    empty 2xx from the other Inbox Placement calls is an error with its
    status, and an empty non-2xx is an error from every call. }
  Missed := '';
  try
    for I := Low(STATUSES) to High(STATUSES) do
    begin
      UseDefaultUrls;
      SweepStatus := STATUSES[I];
      ZBMockResponse(STATUSES[I], '', 'application/json');
      SweepEveryPublicCall(@ExpectEmptyBody);
      if SweepMissed <> '' then
        Missed := Missed + Format('[HTTP %d] %s', [STATUSES[I], SweepMissed]);
    end;
    UseDefaultUrls;
    ZBMockResponse(200, '', 'application/json');
    AssertEquals('the empty result of a delete', '', ZbDeleteInboxPlacementTest('tid'));
  finally
    UseDefaultUrls;
  end;
  AssertEquals('calls that did not treat an empty body as expected', '', Missed);
end;

procedure ExpectDownloadsToRaise(const Name: String; E: Exception);
begin
  { Only a download takes a file-looking body labelled as JSON for the API's
    error; the raw-JSON calls hand their body over as it is. }
  if (Pos('ResultFetch', Name) > 0) or (Pos('ZbWarmupDownload', Name) = 1) then
    ExpectKeyMasked(Name, E);
end;

procedure TTestOffline.TestTheContentTypeAloneMakesA200AnError;
var
  Missed: String;
begin
  { The content-type half of each guard is what catches these bodies. A 200
    labelled text/html whose body parses as JSON is a proxy's or a portal's
    page: an error with the status on every call. A file-looking body
    labelled application/json is the API's error in place of a file: an
    error with the status on every download (bulk getfile, the Warmup CSVs). }
  Missed := '';
  try
    UseDefaultUrls;
    ZBInitialize('content-type-key');
    ZbWarmupInitialize('content-type-warmup-key');
    SweepStatus := 200;
    ZBMockResponse(200, '{"a":1}', 'text/html; charset=UTF-8');
    SweepEveryPublicCall(@ExpectKeyMasked);
    if SweepMissed <> '' then
      Missed := Missed + '[text/html] ' + SweepMissed;
    UseDefaultUrls;
    ZBInitialize('content-type-key');
    ZbWarmupInitialize('content-type-warmup-key');
    ZBMockResponse(200, 'email'#10'labelled-json@example.com'#10, 'application/json');
    SweepEveryPublicCall(@ExpectDownloadsToRaise);
    if SweepMissed <> '' then
      Missed := Missed + '[application/json] ' + SweepMissed;
  finally
    UseDefaultUrls;
  end;
  AssertEquals('calls that took the answer as a result, or lost the status', '', Missed);
end;

var
  { The content type of the current non-JSON sweep. }
  SweepContentType: String;

procedure ExpectNonJsonRejected(const Name: String; E: Exception);
begin
  { The low-level ZB* request functions hand back the response itself. A
    download takes a body that is not JSON as the file, unless it is
    labelled application/json. Every other call hands over JSON, so a body
    that is not JSON is an error with the status. }
  if Copy(Name, 1, 2) = 'ZB' then
    Exit;
  if ((Pos('ResultFetch', Name) > 0) or (Pos('ZbWarmupDownload', Name) = 1)) and
     (SweepContentType <> 'application/json') then
    Exit;
  ExpectKeyMasked(Name, E);
end;

procedure TTestOffline.TestANonJson200IsAnErrorOnEveryJsonCall;
const
  BODIES: array[0..4] of String = ('not json', 'hello', 'email,status'#10'a@example.com,valid'#10,
    '{"a":1} <- proxy note', '{"a":');
  TYPES: array[0..2] of String = ('application/json', 'text/plain', 'text/csv');
var
  B, T: Integer;
  Missed: String;
begin
  { E7: a 2xx whose body is not JSON (a proxy's text, a CSV labelled
    application/json, a JSON value with text after it) did not come from the
    API: an error with status 200 on every JSON call, the raw-JSON calls
    (filters, list evaluator, ZbListS3Files, Inbox Placement) and the Warmup
    JSON calls included. }
  Missed := '';
  try
    for T := Low(TYPES) to High(TYPES) do
      for B := Low(BODIES) to High(BODIES) do
      begin
        UseDefaultUrls;
        ZBInitialize('non-json-key');
        ZbWarmupInitialize('non-json-warmup-key');
        SweepStatus := 200;
        SweepContentType := TYPES[T];
        ZBMockResponse(200, BODIES[B], TYPES[T]);
        SweepEveryPublicCall(@ExpectNonJsonRejected);
        if SweepMissed <> '' then
          Missed := Missed + Format('[%s %s] %s', [TYPES[T], BODIES[B], SweepMissed]);
      end;
  finally
    UseDefaultUrls;
  end;
  AssertEquals('calls that took a non-JSON 200 as a result, or lost the status', '', Missed);
end;

{ -- E7: every JSON call against the strict-JSON corpus ------------------- }

var
  { The corpus body of the current sweep, and whether it is an ACCEPT one. }
  CorpusBody: String;
  CorpusAccept: Boolean;

function IsDownloadCall(const Name: String): Boolean;
begin
  Result := (Pos('ResultFetch', Name) > 0) or (Pos('ZbWarmupDownload', Name) = 1);
end;

function IsBlankJson(const Text: String): Boolean;
var
  I: Integer;
begin
  for I := 1 to Length(Text) do
    if not (Text[I] in [' ', #9, #10, #13]) then
      Exit(False);
  Result := True;
end;

var
  { The public routines that read no typed result (a function returning the
    body as raw JSON, or a procedure), read from the units' interfaces by
    RawJsonRoutines. }
  RawJsonNames: TStringList;

{ Adds the routines in FileName's interface that read no typed result: the
  functions whose result type is String, and the procedures. }
procedure AddRawJsonRoutines(const FileName: String; Names: TStrings);
var
  Lines: TStringList;
  Text, Clean, Lower, Name, ResultType: String;
  I, J, P, Depth: Integer;
begin
  Lines := TStringList.Create;
  try
    Lines.LoadFromFile(FileName);
    Text := Lines.Text;
  finally
    Lines.Free;
  end;
  { Comments can hold anything, so they go first. }
  Clean := '';
  I := 1;
  while I <= Length(Text) do
  begin
    if Text[I] = '{' then
    begin
      while (I <= Length(Text)) and (Text[I] <> '}') do
        Inc(I);
      Inc(I);
    end
    else if (Text[I] = '(') and (I < Length(Text)) and (Text[I + 1] = '*') then
    begin
      J := Pos('*)', Copy(Text, I + 2, MaxInt));
      if J = 0 then
        Break;
      I := I + 2 + J + 1;
    end
    else if (Text[I] = '/') and (I < Length(Text)) and (Text[I + 1] = '/') then
    begin
      while (I <= Length(Text)) and (Text[I] <> #10) do
        Inc(I);
    end
    else
    begin
      Clean := Clean + Text[I];
      Inc(I);
    end;
  end;
  Lower := LowerCase(Clean);
  P := Pos('implementation', Lower);
  if P > 0 then
  begin
    Clean := Copy(Clean, 1, P - 1);
    Lower := Copy(Lower, 1, P - 1);
  end;
  P := Pos('function ', Lower);
  while P > 0 do
  begin
    I := P + Length('function ');
    while (I <= Length(Clean)) and (Clean[I] in [' ', #9, #10, #13]) do
      Inc(I);
    J := I;
    while (J <= Length(Clean)) and (Clean[J] in ['A'..'Z', 'a'..'z', '0'..'9', '_']) do
      Inc(J);
    Name := Copy(Clean, I, J - I);
    while (J <= Length(Clean)) and (Clean[J] in [' ', #9, #10, #13]) do
      Inc(J);
    if (J <= Length(Clean)) and (Clean[J] = '(') then
    begin
      Depth := 0;
      repeat
        if Clean[J] = '(' then
          Inc(Depth)
        else if Clean[J] = ')' then
          Dec(Depth);
        Inc(J);
      until (J > Length(Clean)) or (Depth = 0);
    end;
    while (J <= Length(Clean)) and (Clean[J] in [' ', #9, #10, #13, ':']) do
      Inc(J);
    I := J;
    while (J <= Length(Clean)) and (Clean[J] in ['A'..'Z', 'a'..'z', '0'..'9', '_']) do
      Inc(J);
    ResultType := LowerCase(Copy(Clean, I, J - I));
    if (Name <> '') and (ResultType = 'string') and (Names.IndexOf(Name) < 0) then
      Names.Add(Name);
    P := PosEx('function ', Lower, J);
  end;
  { A procedure returns nothing, so it reads no typed result either. }
  P := Pos('procedure ', Lower);
  while P > 0 do
  begin
    I := P + Length('procedure ');
    while (I <= Length(Clean)) and (Clean[I] in [' ', #9, #10, #13]) do
      Inc(I);
    J := I;
    while (J <= Length(Clean)) and (Clean[J] in ['A'..'Z', 'a'..'z', '0'..'9', '_']) do
      Inc(J);
    Name := Copy(Clean, I, J - I);
    if (Name <> '') and (Names.IndexOf(Name) < 0) then
      Names.Add(Name);
    P := PosEx('procedure ', Lower, J);
  end;
end;

function RawJsonRoutines: TStringList;
const
  UNITS: array[0..5] of String = (
    'zbutility.pas', 'zbgeneric.pas', 'zbvalidation.pas', 'zbbulk.pas', 'zbpriority3.pas', 'zbwarmup.pas'
  );
var
  SrcDir: String;
  I: Integer;
begin
  if RawJsonNames = nil then
  begin
    SrcDir := ExtractFilePath(ParamStr(0)) + 'src' + PathDelim;
    if not FileExists(SrcDir + UNITS[0]) then
      SrcDir := IncludeTrailingPathDelimiter(GetCurrentDir) + 'src' + PathDelim;
    if not FileExists(SrcDir + UNITS[0]) then
      raise Exception.Create('src/ not found beside the test runner or in the working directory');
    RawJsonNames := TStringList.Create;
    for I := Low(UNITS) to High(UNITS) do
      AddRawJsonRoutines(SrcDir + UNITS[I], RawJsonNames);
    { The filters, the list evaluator result, ZbListS3Files, the Inbox
      Placement and the Warmup calls. }
    if RawJsonNames.IndexOf('ZbListS3Files') < 0 then
      raise Exception.Create('the interface scan missed ZbListS3Files');
  end;
  Result := RawJsonNames;
end;

{ A public call that reads the body into a typed result (a record, an
  integer), not a download, a raw-JSON call or a low-level ZB* request. }
function IsTypedCall(const Name: String): Boolean;
var
  Base: String;
begin
  Base := Name;
  if Pos('(', Base) > 0 then
    Base := Copy(Base, 1, Pos('(', Base) - 1);
  Result := (Copy(Base, 1, 2) <> 'ZB') and not IsDownloadCall(Base) and
    (RawJsonRoutines.IndexOf(Base) < 0);
end;

{ Whether Text is a JSON object: its first non-blank character opens one. }
function IsJsonObjectText(const Text: String): Boolean;
var
  I: Integer;
begin
  I := 1;
  while (I <= Length(Text)) and (Text[I] in [' ', #9, #10, #13]) do
    Inc(I);
  Result := (I <= Length(Text)) and (Text[I] = '{');
end;

procedure ExpectCorpusOutcome(const Name: String; E: Exception);
var
  Success: Boolean;
begin
  { The low-level ZB* request functions hand back the response itself. }
  if Copy(Name, 1, 2) = 'ZB' then
    Exit;
  { A download takes any application/json answer as the API's error. An
    empty (zero-byte) 2xx is a Warmup JSON call's documented empty success,
    and ZbDeleteInboxPlacementTest's (E8); a blank one is an error. }
  if IsDownloadCall(Name) then
    Success := False
  else if CorpusAccept then
    { A typed call reads an object: valid JSON of another shape is an error
      with status 200 (E7). }
    Success := not IsTypedCall(Name) or IsJsonObjectText(CorpusBody)
  else
    { Only a zero-byte body is the documented empty success; a blank one is
      not JSON. }
    Success := (CorpusBody = '') and
      ((Pos('ZbWarmup', Name) = 1) or (Name = 'ZbDeleteInboxPlacementTest'));
  if Success then
  begin
    { A typed call whose result needs fields an ACCEPT body lacks (a batch's
      email_batch, a status's or the usage's dates) reports that, with status
      200; it read the body as JSON. When the parser's message quotes the
      body (a date of "0"), FromResponse names the body instead. }
    if (E <> nil) and not ((E is ZbException) and (ZbException(E).StatusCode = 200) and
       (Pos('not valid JSON', E.Message) = 0) and
       ((Pos('" not found while parsing', E.Message) > 0) or (Pos('Invalid date/timestamp', E.Message) > 0) or
        { An empty object, or an object with no field a status has, is not an
          answer to a bulk file call, getapiusage, activity, scoring or
          validatebatch (item 3 of the behaviour fixes). }
        (E.Message = 'Http Error: ZeroBounce returned an unexpected JSON response.') or
        { getcredits and validate need named fields (E7). }
        (Pos('missing or with the wrong JSON type', E.Message) > 0) or
        (((Pos('ZbGetApiUsage', Name) = 1) or (Pos('Status', Name) > 0)) and
         (E.Message = 'Json Error: ' + Trim(CorpusBody))))) then
      SweepMissed := SweepMissed + Format('%s (%s: %s); ', [Name, E.ClassName, E.Message]);
  end
  else
    ExpectKeyMasked(Name, E);
end;

{ The bodies of tests/fixtures/strict-json-corpus.tsv, a byte-identical copy
  of sdk-docs/skills/zerobounce-sdk/references/strict-json-corpus.tsv in
  zerobounce/sdk-docs (standard section 3, check E7); update it from there.
  Each line is REJECT or ACCEPT, a tab, and the body as a JSON-encoded string. }
function FuzzDecode(const Text: String; How: Integer): String; forward;

procedure ReadStrictJsonCorpus(Kinds, Bodies, Lines: TStringList);
var
  Path, Line, Kind, Field: String;
  Source: TStringList;
  I, Tab: Integer;
begin
  Path := ExtractFilePath(ParamStr(0)) + 'tests' + PathDelim + 'fixtures' + PathDelim + 'strict-json-corpus.tsv';
  if not FileExists(Path) then
    Path := IncludeTrailingPathDelimiter(GetCurrentDir) + 'tests' + PathDelim + 'fixtures' + PathDelim +
      'strict-json-corpus.tsv';
  if not FileExists(Path) then
    raise Exception.Create('tests/fixtures/strict-json-corpus.tsv not found');
  Source := TStringList.Create;
  try
    Source.LoadFromFile(Path);
    for I := 0 to Source.Count - 1 do
    begin
      Line := Source[I];
      if (Line = '') or (Line[1] = '#') then
        Continue;
      Tab := Pos(#9, Line);
      if Tab = 0 then
        raise Exception.Create('no tab in corpus line: ' + Line);
      Kind := Copy(Line, 1, Tab - 1);
      if (Kind <> 'ACCEPT') and (Kind <> 'REJECT') then
        raise Exception.Create('bad corpus line: ' + Line);
      { The field is one JSON string. fpjson's GetJSON ends a string at an
        escaped NUL, so it is unescaped here instead. }
      Field := Copy(Line, Tab + 1, MaxInt);
      if (Length(Field) < 2) or (Field[1] <> '"') or (Field[Length(Field)] <> '"') then
        raise Exception.Create('bad corpus field: ' + Line);
      Kinds.Add(Kind);
      Bodies.Add(FuzzDecode(Copy(Field, 2, Length(Field) - 2), 2));
      Lines.Add(Line);
    end;
  finally
    Source.Free;
  end;
end;

procedure TTestOffline.TestEveryJsonCallTakesOnlyStrictJson;
var
  Kinds, Bodies, Lines: TStringList;
  I: Integer;
  Missed: String;
begin
  { Every call against every corpus body on an HTTP 200 application/json: a
    REJECT body is an error with status 200, an ACCEPT body the result. }
  Kinds := TStringList.Create;
  Bodies := TStringList.Create;
  Lines := TStringList.Create;
  Missed := '';
  try
    ReadStrictJsonCorpus(Kinds, Bodies, Lines);
    { 42 REJECT and 9 ACCEPT lines when this was written. }
    AssertTrue(Format('only %d corpus lines', [Bodies.Count]), Bodies.Count >= 51);
    { The NUL line decodes whole: the body is the object and a NUL byte. }
    AssertTrue('the corpus has the NUL body', Bodies.IndexOf('{"a":1}'#0) >= 0);
    for I := 0 to Bodies.Count - 1 do
    begin
      UseDefaultUrls;
      ZBInitialize('corpus-key');
      ZbWarmupInitialize('corpus-warmup-key');
      SweepStatus := 200;
      CorpusBody := Bodies[I];
      CorpusAccept := Kinds[I] = 'ACCEPT';
      ZBMockResponse(200, Bodies[I], 'application/json');
      SweepEveryPublicCall(@ExpectCorpusOutcome);
      if SweepMissed <> '' then
        Missed := Missed + Format('[%s] %s', [Lines[I], SweepMissed]);
    end;
  finally
    UseDefaultUrls;
    Kinds.Free;
    Bodies.Free;
    Lines.Free;
  end;
  AssertEquals('calls that took a REJECT body or refused an ACCEPT one', '', Missed);
end;

{ -- S4/S7: redaction is closed under encoding ---------------------------- }

const
  { Every character JSON or URL encoding changes, and a space. }
  FUZZ_KEY = 'fz a"b/c\d+e%f&g=h<i>j''k';
  FUZZ_WARMUP_KEY = 'wz a"b/c\d+e%f&g=h<i>j''k';
  FUZZ_SMTP_USER = 'us a"b/c\d+e%f&g=h<i>j''k';
  FUZZ_SMTP_PASSWORD = 'pw a"b/c\d+e%f&g=h<i>j''k';

var
  FuzzSeed: Cardinal;
  FuzzDesc: String;
  { The secret the current fuzz sweep checks, besides FUZZ_KEY. }
  FuzzSecret: String;

{$PUSH}{$Q-}{$R-}
function FuzzNext: Cardinal;
begin
  { A fixed linear congruential generator, so a failure repeats. }
  FuzzSeed := FuzzSeed * 1664525 + 1013904223;
  Result := FuzzSeed shr 8;
end;
{$POP}

{ One encoding a server or proxy may apply: URL-encoding with a space as %20
  (0) or '+' (1), JSON escaping (2), JSON escaping with '/' as '\/' (3). }
function FuzzEncode(const Text: String; How: Integer): String;
const
  HEX = '0123456789ABCDEF';
var
  I: Integer;
  C: Char;
begin
  Result := '';
  for I := 1 to Length(Text) do
  begin
    C := Text[I];
    if How >= 2 then
    begin
      if (C = '"') or (C = '\') or ((How = 3) and (C = '/')) then
        Result := Result + '\';
      Result := Result + C;
    end
    else if C in ['A'..'Z', 'a'..'z', '0'..'9', '-', '.', '_', '~'] then
      Result := Result + C
    else if (C = ' ') and (How = 1) then
      Result := Result + '+'
    else
      Result := Result + '%' + HEX[(Ord(C) shr 4) + 1] + HEX[(Ord(C) and 15) + 1];
  end;
end;

function FuzzHex(C: Char): Integer;
begin
  case C of
    '0'..'9': Result := Ord(C) - Ord('0');
    'a'..'f': Result := Ord(C) - Ord('a') + 10;
    'A'..'F': Result := Ord(C) - Ord('A') + 10;
  else
    Result := -1;
  end;
end;

{ One decoding: %XX (0), %XX and '+' (1), JSON unescaping (2), written apart
  from the SDK's own. }
function FuzzDecode(const Text: String; How: Integer): String;
const
  FROM_CHARS = '"\/bfnrt';
var
  I, K, CodePoint: Integer;
  ToChars: String;
begin
  ToChars := '"\/'#8#12#10#13#9;
  Result := '';
  I := 1;
  while I <= Length(Text) do
  begin
    if (How < 2) and (Text[I] = '%') and (I + 2 <= Length(Text)) and (FuzzHex(Text[I + 1]) >= 0) and
       (FuzzHex(Text[I + 2]) >= 0) then
    begin
      Result := Result + Chr(FuzzHex(Text[I + 1]) * 16 + FuzzHex(Text[I + 2]));
      Inc(I, 3);
    end
    else if (How = 1) and (Text[I] = '+') then
    begin
      Result := Result + ' ';
      Inc(I);
    end
    else if (How = 2) and (Text[I] = '\') and (I < Length(Text)) and (Pos(Text[I + 1], FROM_CHARS) > 0) then
    begin
      Result := Result + ToChars[Pos(Text[I + 1], FROM_CHARS)];
      Inc(I, 2);
    end
    else if (How = 2) and (Text[I] = '\') and (I + 5 <= Length(Text)) and (Text[I + 1] = 'u') and
            (FuzzHex(Text[I + 2]) >= 0) and (FuzzHex(Text[I + 3]) >= 0) and (FuzzHex(Text[I + 4]) >= 0) and
            (FuzzHex(Text[I + 5]) >= 0) then
    begin
      CodePoint := 0;
      for K := 2 to 5 do
        CodePoint := CodePoint * 16 + FuzzHex(Text[I + K]);
      if CodePoint < $80 then
        Result := Result + Chr(CodePoint)
      else if CodePoint < $800 then
        Result := Result + Chr($C0 or (CodePoint shr 6)) + Chr($80 or (CodePoint and $3F))
      else
        Result := Result + Chr($E0 or (CodePoint shr 12)) + Chr($80 or ((CodePoint shr 6) and $3F)) +
          Chr($80 or (CodePoint and $3F));
      Inc(I, 6);
    end
    else
    begin
      Result := Result + Text[I];
      Inc(I);
    end;
  end;
end;

{ Whether Secret is in Text or in any view of it decoded up to Layers times,
  in any order. }
function FuzzSecretReadable(const Text, Secret: String; Layers: Integer): Boolean;
var
  How: Integer;
begin
  Result := Pos(Secret, Text) > 0;
  if Result or (Layers = 0) then
    Exit;
  for How := 0 to 2 do
    if FuzzSecretReadable(FuzzDecode(Text, How), Secret, Layers - 1) then
      Exit(True);
end;

{ A random composition of up to three encodings of Secret; FuzzDesc gets the
  sequence, e.g. "2,0". }
function FuzzSpelling(const Secret: String): String;
var
  Layers, I, How: Integer;
begin
  Result := Secret;
  FuzzDesc := '';
  Layers := FuzzNext mod 4;
  for I := 1 to Layers do
  begin
    How := FuzzNext mod 4;
    Result := FuzzEncode(Result, How);
    if FuzzDesc <> '' then
      FuzzDesc := FuzzDesc + ',';
    FuzzDesc := FuzzDesc + IntToStr(How);
  end;
end;

{ A body quoting a spelling with a 4xx: a JSON error (one more JSON escape,
  which the SDK's parser undoes) or a text one. }
procedure MockFuzzedEcho(const Spelling: String; Round: Integer);
begin
  if Odd(Round) then
    ZBMockResponse(400, '{"error":"Invalid API key ' + FuzzEncode(Spelling, 2) + '"}', 'application/json')
  else
    ZBMockResponse(400, 'Bad Request: [' + Spelling + '] end', 'text/plain');
end;

procedure ExpectNoDecodableSecret(const Name: String; E: Exception);
var
  Text: String;
begin
  if Copy(Name, 1, 2) = 'ZB' then
    Exit;
  if E = nil then
  begin
    SweepMissed := SweepMissed + Name + ' (returned); ';
    Exit;
  end;
  Text := E.Message;
  if E is ZbException then
    Text := Text + ' | ' + ZbException(E).Payload;
  if FuzzSecretReadable(Text, FUZZ_KEY, 3) or
     ((Pos('ZbWarmup', Name) = 1) and FuzzSecretReadable(Text, FuzzSecret, 3)) then
    SweepMissed := SweepMissed + Format('%s, encodings [%s]: %s; ', [Name, FuzzDesc, Text]);
end;

procedure TTestOffline.TestRedactionIsClosedUnderEncoding;
var
  Round: Integer;
  Spelling, Text, Missed: String;
begin
  { Standard section 3: whatever composition of up to three URL and JSON
    encodings a body uses to quote the API key, the Warmup key or the SMTP
    credentials, no decoded view of the message or the Payload of any error
    holds it. }
  Missed := '';
  FuzzSeed := 20261112;
  try
    for Round := 0 to 39 do
    begin
      UseDefaultUrls;
      ZBInitialize(FUZZ_KEY);
      ZbWarmupInitialize(FUZZ_WARMUP_KEY);
      FuzzSecret := FUZZ_WARMUP_KEY;
      { Each body quotes the key a non-Warmup call sends, or the Warmup key. }
      if Odd(Round div 2) then
        Spelling := FuzzSpelling(FUZZ_WARMUP_KEY)
      else
        Spelling := FuzzSpelling(FUZZ_KEY);
      MockFuzzedEcho(Spelling, Round);
      SweepEveryPublicCall(@ExpectNoDecodableSecret);
      if SweepMissed <> '' then
        Missed := Missed + SweepMissed;
    end;
    for Round := 0 to 199 do
    begin
      UseDefaultUrls;
      ZbWarmupInitialize('fuzz-smtp-warmup-key');
      if Round mod 3 = 0 then
        FuzzSecret := FUZZ_SMTP_USER
      else
        FuzzSecret := FUZZ_SMTP_PASSWORD;
      Spelling := FuzzSpelling(FuzzSecret);
      MockFuzzedEcho(Spelling, Round);
      try
        ZbWarmupTestSmtpConfiguration('s@example.com', FUZZ_SMTP_USER, FUZZ_SMTP_PASSWORD,
          'smtp.example.com', 587);
        Missed := Missed + 'ZbWarmupTestSmtpConfiguration (returned); ';
      except
        on E: Exception do
        begin
          Text := E.Message;
          if E is ZbException then
            Text := Text + ' | ' + ZbException(E).Payload;
          if FuzzSecretReadable(Text, FuzzSecret, 3) then
            Missed := Missed + Format('ZbWarmupTestSmtpConfiguration, encodings [%s]: %s; ', [FuzzDesc, Text]);
        end;
      end;
    end;
  finally
    UseDefaultUrls;
  end;
  AssertEquals('errors with a secret readable in a decoded view', '', Missed);
end;

procedure TTestOffline.TestABodyStillHoldingTheKeyAfterMaskingIsDropped;
var
  Thrice: String;
begin
  { A spelling no list of generated forms covers (three URL layers) is
    dropped whole, with a message that says why; text without the secret is
    kept as it is. }
  Thrice := FuzzEncode(FuzzEncode(FuzzEncode(FUZZ_KEY, 0), 0), 1);
  AssertEquals(ZB_SECRET_OMITTED_MESSAGE, ZbMaskSecret('echo [' + Thrice + '] end', FUZZ_KEY));
  AssertEquals('nothing secret here %41 A', ZbMaskSecret('nothing secret here %41 A', FUZZ_KEY));
end;

{ -- E7: typed calls and the shape of the JSON ---------------------------- }

var
  ShapeTypedCalls: Integer;

procedure ExpectShapeOutcome(const Name: String; E: Exception);
begin
  if (Copy(Name, 1, 2) = 'ZB') or IsDownloadCall(Name) then
    Exit;
  if IsTypedCall(Name) then
  begin
    Inc(ShapeTypedCalls);
    ExpectKeyMasked(Name, E);
  end
  else if (E <> nil) and not ((E is ZbException) and (ZbException(E).StatusCode = 200)) then
    SweepMissed := SweepMissed + Format('%s (%s: %s); ', [Name, E.ClassName, E.Message]);
end;

procedure TTestOffline.TestTypedCallsRejectJsonOfTheWrongShape;
const
  { Arrays a decoder could read into a record by position too. }
  BODIES: array[0..13] of String = ('0', '1.5', 'true', 'false', 'null', '"x"', '[]', '[{}]', ' [ ] ',
    '["x"]', '["a@example.com",10]', '[true,"3"]', '["7"]', '["a@b.c","valid"]');
var
  I: Integer;
  Missed: String;
begin
  { JSON of a shape no typed call reads is an API error with status 200 on
    every typed call, never a result filled with defaults. A raw-JSON call
    hands it over. }
  Missed := '';
  ShapeTypedCalls := 0;
  try
    for I := Low(BODIES) to High(BODIES) do
    begin
      UseDefaultUrls;
      ZBInitialize('shape-key');
      ZbWarmupInitialize('shape-warmup-key');
      SweepStatus := 200;
      ZBMockResponse(200, BODIES[I], 'application/json');
      SweepEveryPublicCall(@ExpectShapeOutcome);
      if SweepMissed <> '' then
        Missed := Missed + Format('[%s] %s', [BODIES[I], SweepMissed]);
    end;
  finally
    UseDefaultUrls;
  end;
  AssertTrue(Format('only %d typed calls swept', [ShapeTypedCalls]), ShapeTypedCalls > 200);
  AssertEquals('typed calls that took JSON of the wrong shape', '', Missed);
end;

procedure ExpectDeepOutcome(const Name: String; E: Exception);
begin
  if Copy(Name, 1, 2) = 'ZB' then
    Exit;
  ExpectKeyMasked(Name, E);
end;

procedure TTestOffline.TestADeeplyNestedBodyIsAnErrorOnEveryCall;
begin
  { Nested deeper than the strict-JSON scanner's limit: an error with status
    200 on every call, not a crash. }
  try
    UseDefaultUrls;
    ZBInitialize('depth-key');
    ZbWarmupInitialize('depth-warmup-key');
    SweepStatus := 200;
    ZBMockResponse(200, StringOfChar('[', 200000), 'application/json');
    SweepEveryPublicCall(@ExpectDeepOutcome);
  finally
    UseDefaultUrls;
  end;
  AssertEquals('calls that took 200000 nested [', '', SweepMissed);
end;

{ Every byte of Text as %XX, lower- or upper-case hex: a spelling the SDK
  never generates, so only the decode check sees the secret in it. }
function PercentEveryByte(const Text: String; Lower: Boolean): String;
var
  I: Integer;
begin
  Result := '';
  for I := 1 to Length(Text) do
    if Lower then
      Result := Result + '%' + LowerCase(IntToHex(Ord(Text[I]), 2))
    else
      Result := Result + '%' + IntToHex(Ord(Text[I]), 2);
end;

{ Every byte of an ASCII string as a JSON \u00XX escape. }
function UnicodeEveryByte(const Text: String): String;
var
  I: Integer;
begin
  Result := '';
  for I := 1 to Length(Text) do
    Result := Result + '\u' + LowerCase(IntToHex(Ord(Text[I]), 4));
end;

procedure TTestOffline.TestEachDecodeStepOfTheRedactionCheckIsNeeded;
var
  Url4: String;
  I: Integer;

  procedure ExpectOmitted(const What, Spelling: String; const Secret: String = FUZZ_KEY);
  begin
    AssertEquals(What, ZB_SECRET_OMITTED_MESSAGE, ZbMaskSecret('echo [' + Spelling + '] end', Secret));
  end;

begin
  { Every spelling below is one the SDK does not generate, and one decode step
    (or layer) alone makes the key readable again: removing that step lets
    the text through. A NUL (%00, \u0000) does not end the search. }
  Url4 := FUZZ_KEY;
  for I := 1 to 4 do
    Url4 := FuzzEncode(Url4, 0);
  ExpectOmitted('percent, upper-case hex', PercentEveryByte(FUZZ_KEY, False));
  ExpectOmitted('percent, lower-case hex', PercentEveryByte(FUZZ_KEY, True));
  ExpectOmitted('after invalid UTF-8', '%ff%fe%c3%28 [' + PercentEveryByte(FUZZ_KEY, True));
  ExpectOmitted('plus as space', FuzzEncode(FuzzEncode(FUZZ_KEY, 1), 0));
  ExpectOmitted('\u escapes', UnicodeEveryByte(FUZZ_KEY));
  ExpectOmitted('surrogate pair', 'k\ud83d\udd11y', 'k'#$F0#$9F#$94#$91'y');
  { A \uXXXX escape for each UTF-8 sequence length the decoder writes: 1 byte
    (above), 2 bytes (U+00E9), 3 bytes (U+20AC), 4 bytes (the pair above, and
    upper-case hex here). }
  ExpectOmitted('\u escape, 2-byte UTF-8', 'k\u00e9y', 'k'#$C3#$A9'y');
  ExpectOmitted('\u escape, 3-byte UTF-8', 'k\u20ACy', 'k'#$E2#$82#$AC'y');
  ExpectOmitted('\u escape, 4-byte UTF-8', 'k\uD83D\uDD11y', 'k'#$F0#$9F#$94#$91'y');
  ExpectOmitted('four URL layers', Url4);
  ExpectOmitted('after %00', 'bad %00 then ' + PercentEveryByte(FUZZ_KEY, False));
  ExpectOmitted('after \u0000', 'bad \u0000 then ' + UnicodeEveryByte(FUZZ_KEY));
  { The control: a NUL and escapes with no key behind them stay. }
  AssertEquals('nothing secret %00 here \u0000 %41',
    ZbMaskSecret('nothing secret %00 here \u0000 %41', FUZZ_KEY));
end;

procedure ExpectBodyOmitted(const Name: String; E: Exception);
begin
  if Copy(Name, 1, 2) = 'ZB' then
    Exit;
  { A Warmup JSON call takes a 200 JSON body as its result, whatever it says. }
  if (E = nil) and (SweepStatus = 200) and (Pos('ZbWarmup', Name) = 1) and not IsDownloadCall(Name) then
    Exit;
  if not (E is ZbException) then
  begin
    if E = nil then
      SweepMissed := SweepMissed + Name + ' (returned); '
    else
      SweepMissed := SweepMissed + Format('%s (%s: %s); ', [Name, E.ClassName, E.Message]);
    Exit;
  end;
  if ZbException(E).StatusCode <> SweepStatus then
    SweepMissed := SweepMissed + Format('%s (status %d); ', [Name, ZbException(E).StatusCode])
  else if FuzzSecretReadable(E.Message + ' | ' + ZbException(E).Payload, FUZZ_KEY, 4) then
    SweepMissed := SweepMissed + Format('%s: %s; ', [Name, E.Message]);
end;

procedure TTestOffline.TestANulInTheBodyDoesNotEndTheRedactionCheck;
var
  Encoded: String;
begin
  { A %00 before the key, fully percent-encoded, at 400 and on a 200 dead-key
    answer: no call lets the key through. }
  Encoded := PercentEveryByte(FUZZ_KEY, False);
  try
    UseDefaultUrls;
    ZBInitialize(FUZZ_KEY);
    ZbWarmupInitialize(FUZZ_KEY);
    SweepStatus := 400;
    ZBMockResponse(400, 'bad %00 then ' + Encoded, 'text/plain');
    SweepEveryPublicCall(@ExpectBodyOmitted);
    AssertEquals('400: calls that let the key through', '', SweepMissed);
    SweepStatus := 200;
    ZBMockResponse(200, '{"error":"bad %00 then ' + Encoded + '"}', 'application/json');
    SweepEveryPublicCall(@ExpectBodyOmitted);
    AssertEquals('200: calls that let the key through', '', SweepMissed);
  finally
    UseDefaultUrls;
  end;
end;

{ -- E7: field types are part of the shape ------------------------------- }

{ What one call raised for the mocked body: '' for a result, 'E200' for a
  ZbException with status 200, else the exception's class and message. }
function OutcomeOf(E: Exception): String;
begin
  if E = nil then
    Result := ''
  else if (E is ZbException) and (ZbException(E).StatusCode = 200) then
    Result := 'E200'
  else
    Result := E.ClassName + ': ' + E.Message;
end;

procedure ExpectFieldError(const What, Body: String; E: Exception);
begin
  if OutcomeOf(E) <> 'E200' then
    SweepMissed := SweepMissed + Format('%s with %s (%s); ', [What, Body, OutcomeOf(E)]);
end;

procedure TTestOffline.TestTypedCallsRejectFieldsOfTheWrongType;
const
  { A JSON integer is an answer only when it is a whole number in the range
    of Integer: no fraction or exponent, nothing past High(Integer). }
  CREDITS: array[0..17] of String = ('{}', '{"Credits":null}', '{"Credits":true}',
    '{"Credits":5.5}', '{"Credits":"abc"}', '{"Credits":"5.0"}', '{"Credits":""}', '{"Credits":" 5"}',
    '{"Credits":"5abc"}', '{"Credits":"99999999999999999999"}', '{"Credits":[1]}', '{"Credits":{}}',
    '{"Credits":5.0}', '{"Credits":1e3}', '{"Credits":2147483648}', '{"Credits":-2147483649}',
    '{"Credits":9223372036854775808}', '{"Credits":99999999999999999999}');
  { A score sent as a string must hold an integer. }
  SCORES: array[0..7] of String = ('{"email":"a@b.c","score":5.5}', '{"email":"a@b.c","score":"5.5"}',
    '{"email":"a@b.c","score":"abc"}', '{"email":"a@b.c","score":" 9"}', '{"email":"a@b.c","score":""}',
    { Outside the Integer range: the score is an Integer, so these are errors too. }
    '{"email":"a@b.c","score":99999999999}', '{"email":"a@b.c","score":2147483648}',
    '{"email":"a@b.c","score":-2147483649}');
  VALIDATE: array[0..10] of String = ('{}', '{"address":true,"status":"valid"}',
    '{"address":"a@b.c","status":5}', '{"status":"valid"}', '{"address":"a@b.c"}',
    '{"address":null,"status":"valid"}', '{"address":"a@b.c","status":null}',
    '{"address":"a@b.c","status":"valid","free_email":"maybe"}',
    '{"address":"a@b.c","status":"valid","domain_age_days":9692}',
    '{"address":"a@b.c","status":"valid","catchall_domain":"no"}',
    '{"address":"a@b.c","status":"valid","Message":7}');
  ROWS: array[0..5] of String = ('{}', '{"status":"valid"}', '{"address":"a@b.c"}',
    '{"address":null,"status":"valid"}', '{"address":"a@b.c","status":null}',
    '{"address":"a@b.c","status":5}');
var
  I: Integer;
  Emails: array[0..0] of TZbEmailAndIp;
  Body: String;
begin
  { checks.md E7: getcredits, validate and each batch row with a missing,
    null or wrong-typed field fail with status 200; nothing is coerced or
    defaulted. }
  SweepMissed := '';
  Emails[0].Email := 'a@b.c';
  Emails[0].Ip := '';
  try
    UseDefaultUrls;
    ZBInitialize('field-types');
    for I := Low(CREDITS) to High(CREDITS) do
    begin
      ZBMockResponse(200, CREDITS[I], 'application/json');
      try ZbGetCredits; ExpectFieldError('ZbGetCredits', CREDITS[I], nil);
      except on E: Exception do ExpectFieldError('ZbGetCredits', CREDITS[I], E); end;
    end;
    for I := Low(VALIDATE) to High(VALIDATE) do
    begin
      ZBMockResponse(200, VALIDATE[I], 'application/json');
      try ZbValidateEmail('a@b.c'); ExpectFieldError('ZbValidateEmail', VALIDATE[I], nil);
      except on E: Exception do ExpectFieldError('ZbValidateEmail', VALIDATE[I], E); end;
      try CallTransport(tpFormPost); ExpectFieldError('ZbValidateEmail(UsePost)', VALIDATE[I], nil);
      except on E: Exception do ExpectFieldError('ZbValidateEmail(UsePost)', VALIDATE[I], E); end;
    end;
    for I := Low(ROWS) to High(ROWS) do
    begin
      Body := '{"email_batch":[' + ROWS[I] + '],"errors":[]}';
      ZBMockResponse(200, Body, 'application/json');
      try ZbBatchValidateEmails(Emails); ExpectFieldError('ZbBatchValidateEmails', Body, nil);
      except on E: Exception do ExpectFieldError('ZbBatchValidateEmails', Body, E); end;
    end;
    for I := Low(SCORES) to High(SCORES) do
    begin
      ZBMockResponse(200, SCORES[I], 'application/json');
      try ZbScoreEmail('a@b.c'); ExpectFieldError('ZbScoreEmail', SCORES[I], nil);
      except on E: Exception do ExpectFieldError('ZbScoreEmail', SCORES[I], E); end;
    end;
    ZBMockResponse(200, '{"email":"a@b.c","score":"10"}', 'application/json');
    try AssertEquals(10, ZbScoreEmail('a@b.c').Score);
    except on E: Exception do ExpectFieldError('ZbScoreEmail "10" read', E.Message, nil); end;
    ZBMockResponse(200, '{"total":5.5}', 'application/json');
    try ZbGetApiUsage; ExpectFieldError('ZbGetApiUsage', 'total 5.5', nil);
    except on E: Exception do ExpectFieldError('ZbGetApiUsage', 'total 5.5', E); end;
  finally
    UseDefaultUrls;
  end;
  AssertEquals('typed calls that took a field of the wrong type', '', SweepMissed);
end;

var
  { The outcome of each typed call of the last field sweep, as Name=Outcome. }
  FieldOutcomes: TStringList;

procedure RecordFieldOutcome(const Name: String; E: Exception);
begin
  if (Copy(Name, 1, 2) = 'ZB') or not IsTypedCall(Name) then
    Exit;
  FieldOutcomes.Values[Name] := OutcomeOf(E);
  if FieldOutcomes.Values[Name] = '' then
    FieldOutcomes.Values[Name] := 'OK';
end;

{ Every field name a response model reads (GetString, GetInteger, GetBoolean,
  GetArray, GetRequiredString, and score), scanned from src/, so a field added
  later is swept too. }
function ModelFieldNames: TStringList;
const
  UNITS: array[0..3] of String = ('zbstructures.pas', 'zbgeneric.pas', 'zbvalidation.pas', 'zbbulk.pas');
  READERS: array[0..7] of String = ('GetString(''', 'GetInteger(''', 'GetBoolean(''', 'GetArray(''',
    'GetRequiredString(''', 'GetOptionalArray(''', 'GetOptionalObject(''', 'GetMessageText(''');
var
  SrcDir, Text, Name: String;
  Source: TStringList;
  U, R, P, Q: Integer;
begin
  Result := TStringList.Create;
  Result.Sorted := True;
  Result.Duplicates := dupIgnore;
  Result.CaseSensitive := True;
  SrcDir := ExtractFilePath(ParamStr(0)) + 'src' + PathDelim;
  if not FileExists(SrcDir + UNITS[0]) then
    SrcDir := IncludeTrailingPathDelimiter(GetCurrentDir) + 'src' + PathDelim;
  Source := TStringList.Create;
  try
    for U := Low(UNITS) to High(UNITS) do
    begin
      Source.LoadFromFile(SrcDir + UNITS[U]);
      Text := Source.Text;
      for R := Low(READERS) to High(READERS) do
      begin
        P := Pos(READERS[R], Text);
        while P > 0 do
        begin
          Q := PosEx('''', Text, P + Length(READERS[R]));
          Name := Copy(Text, P + Length(READERS[R]), Q - P - Length(READERS[R]));
          if (Name <> '') and (Pos(' ', Name) = 0) then
            Result.Add(Name);
          P := PosEx(READERS[R], Text, Q);
        end;
      end;
    end;
  finally
    Source.Free;
  end;
  Result.Add('score');
  { Read through a helper that takes the key as a variable. }
  Result.Add('integrations');
  Result.Add('services');
end;

{ A JSON object every typed call takes, with Field (and a row of each list
  carrying it) given as Value when WithField. }
function FieldSweepBody(const Field: String; WithField: Boolean; const Value: String = '{}'): String;
const
  BASE: array[0..11] of String = (
    'success', 'true', 'message', '"File Accepted"', 'file_id', '"fid"', 'file_name', '"f.csv"',
    'Credits', '"7"', 'address', '"a@b.c"');
  MORE: array[0..9] of String = (
    'status', '"valid"', 'start_date', '"1/12/2010"', 'end_date', '"12/1/2030"',
    'upload_date', '"2023-04-26T17:52:23Z"', 'complete_percentage', '"100%"');
var
  I: Integer;
  Wrong, Row, Small, Integrations, Services: String;
begin
  Wrong := '';
  if WithField then
    Wrong := '"' + Field + '":' + Value;
  Result := '{' + Wrong;
  I := Low(BASE);
  while I < High(BASE) do
  begin
    if not WithField or (BASE[I] <> Field) then
      Result := Result + IfThen(Length(Result) > 1, ',', '') + '"' + BASE[I] + '":' + BASE[I + 1];
    Inc(I, 2);
  end;
  I := Low(MORE);
  while I < High(MORE) do
  begin
    if not WithField or (MORE[I] <> Field) then
      Result := Result + ',"' + MORE[I] + '":' + MORE[I + 1];
    Inc(I, 2);
  end;
  Row := '{"address":"a@b.c","status":"valid"';
  if WithField and (Field <> 'address') and (Field <> 'status') then
    Row := Row + ',' + Wrong
  else if WithField then
    Row := '{' + Wrong + IfThen(Field = 'address', ',"status":"valid"', ',"address":"a@b.c"');
  Row := Row + '}';
  Small := '{' + Wrong + '}';
  if not WithField or (Field <> 'email_batch') then
    Result := Result + ',"email_batch":[' + Row + ']';
  if not WithField or (Field <> 'errors') then
    Result := Result + ',"errors":[' + Small + ']';
  if not WithField or (Field <> 'other_domain_formats') then
    Result := Result + ',"other_domain_formats":[' + Small + ']';
  { domain_detected_services is an object of two lists of entries (name, key,
    category); integrations and services live inside it, not at the top. }
  if not WithField or (Field <> 'domain_detected_services') then
  begin
    Integrations := '[' + Small + ']';
    Services := '[' + Small + ']';
    if WithField and (Field = 'integrations') then
      Integrations := Value;
    if WithField and (Field = 'services') then
      Services := Value;
    Result := Result + ',"domain_detected_services":{"integrations":' + Integrations +
      ',"services":' + Services + '}';
  end;
  Result := Result + '}';
end;

procedure TTestOffline.TestEveryFieldAModelReadsIsTypeChecked;
const
  { One value of each JSON type; a field takes at most one of them. }
  WRONG: array[0..4] of String = ('7.5', 'true', '"zz-7"', '[1]', '{}');
var
  Fields, Accepting: TStringList;
  All, Missed: String;
  I, J, V, Rejected, TypesRejected: Integer;
begin
  { E7 by construction: every field any model reads, given as an object (a
    type no scalar or list field takes), fails every typed call with 200; and
    each field alone, given a value of each JSON type in turn, is rejected
    (by a typed call that takes the same body without it) for at least four
    of the five types: everything but its own. }
  Fields := ModelFieldNames;
  FieldOutcomes := TStringList.Create;
  Accepting := TStringList.Create;
  Missed := '';
  try
    { 70 fields when this was written. }
    AssertTrue(Format('only %d fields scanned', [Fields.Count]), Fields.Count >= 65);
    UseDefaultUrls;
    ZBInitialize('field-sweep');
    ZbWarmupInitialize('field-sweep-warmup');
    All := '{';
    for I := 0 to Fields.Count - 1 do
      All := All + IfThen(I > 0, ',', '') + '"' + Fields[I] + '":{}';
    All := All + '}';
    ZBMockResponse(200, All, 'application/json');
    SweepEveryPublicCall(@RecordFieldOutcome);
    AssertTrue(Format('only %d typed calls swept', [FieldOutcomes.Count]), FieldOutcomes.Count > 25);
    for J := 0 to FieldOutcomes.Count - 1 do
      if FieldOutcomes.ValueFromIndex[J] <> 'E200' then
        Missed := Missed + Format('%s with every field wrong (%s); ', [FieldOutcomes.Names[J], FieldOutcomes.ValueFromIndex[J]]);
    for I := 0 to Fields.Count - 1 do
    begin
      FieldOutcomes.Clear;
      ZBMockResponse(200, FieldSweepBody(Fields[I], False), 'application/json');
      SweepEveryPublicCall(@RecordFieldOutcome);
      Accepting.Clear;
      for J := 0 to FieldOutcomes.Count - 1 do
        if FieldOutcomes.ValueFromIndex[J] = 'OK' then
          Accepting.Add(FieldOutcomes.Names[J]);
      TypesRejected := 0;
      for V := Low(WRONG) to High(WRONG) do
      begin
        FieldOutcomes.Clear;
        ZBMockResponse(200, FieldSweepBody(Fields[I], True, WRONG[V]), 'application/json');
        SweepEveryPublicCall(@RecordFieldOutcome);
        Rejected := 0;
        for J := 0 to Accepting.Count - 1 do
          if FieldOutcomes.Values[Accepting[J]] = 'E200' then
            Inc(Rejected);
        if Rejected > 0 then
          Inc(TypesRejected);
      end;
      if TypesRejected < 4 then
        Missed := Missed + Format('%s is rejected for only %d JSON types; ', [Fields[I], TypesRejected]);
    end;
  finally
    UseDefaultUrls;
    Fields.Free;
    Accepting.Free;
    FreeAndNil(FieldOutcomes);
  end;
  AssertEquals('fields of the wrong type that a typed call took', '', Missed);
end;

procedure TTestOffline.TestDocumentedExamplesStillParse;
const
  ROW = '{"address":"valid@example.com","status":"valid","sub_status":"","free_email":false,' +
    '"did_you_mean":null,"account":null,"domain":null,"domain_age_days":"9692","smtp_provider":"example",' +
    '"catchall_domain":false,"mx_found":"true","mx_record":"mx.example.com","firstname":"zero",' +
    '"lastname":"bounce","gender":"male","country":"United States","region":"Florida",' +
    '"city":"West Palm Beach","zipcode":"33401","processed_at":"2023-03-23 13:30:28.105"}';
  NULL_ROW = '{"address":"invalid@example.com","status":"invalid","sub_status":"failed_syntax_check",' +
    '"free_email":false,"did_you_mean":null,"account":"","domain":null,"domain_age_days":"",' +
    '"smtp_provider":"","mx_found":"false","mx_record":null,"firstname":"","lastname":"",' +
    '"gender":"","country":null,"region":null,"city":null,"zipcode":null,' +
    '"processed_at":"2023-04-05 08:55:40.661"}';
  USAGE_FIELDS: array[0..32] of String = ('status_invalid', 'status_catch_all', 'status_do_not_mail',
    'status_spamtrap', 'status_unknown', 'sub_status_toxic', 'sub_status_disposable', 'sub_status_role_based',
    'sub_status_possible_trap', 'sub_status_global_suppression', 'sub_status_timeout_exceeded',
    'sub_status_mail_server_temporary_error', 'sub_status_mail_server_did_not_respond',
    'sub_status_greylisted', 'sub_status_antispam_system', 'sub_status_does_not_accept_mail',
    'sub_status_exception_occurred', 'sub_status_failed_syntax_check', 'sub_status_mailbox_not_found',
    'sub_status_unroutable_ip_address', 'sub_status_possible_typo', 'sub_status_no_dns_entries',
    'sub_status_role_based_catch_all', 'sub_status_accept_all', 'sub_status_mailbox_quota_exceeded',
    'sub_status_forcible_disconnect', 'sub_status_failed_smtp_connection', 'sub_status_mx_forward',
    'sub_status_alternate', 'sub_status_allowed', 'sub_status_blocked', 'sub_status_gold',
    'sub_status_role_based_accept_all');
  STATUS_OK = '{"success":true,"file_id":"e90e9b1d-8dc7-40eb-a7d9-999d52086a56","file_name":"emails2.txt",' +
    '"upload_date":"2023-04-26T17:52:23Z","file_status":"Processing","complete_percentage":"100%",' +
    '"error_reason":null,"return_url":"https://mock.value.com/"}';
  STATUS_DELETED = '{"success":true,"file_id":"e90e9b1d-8dc7-40eb-a7d9-999d52086a56","file_name":"emails2.txt",' +
    '"upload_date":"2023-04-26T17:52:23Z","file_status":"Deleted","complete_percentage":"0%",' +
    '"error_reason":"mock value","return_url":null}';
var
  Usage, Missed: String;
  I: Integer;
  Emails: array[0..0] of TZbEmailAndIp;
  Params: TZbBulkParams;

  procedure Serve(const Body: String);
  begin
    ZBMockResponse(200, Body, 'application/json');
  end;

  procedure Fail(const What: String; E: Exception);
  begin
    Missed := Missed + Format('%s (%s: %s); ', [What, E.ClassName, E.Message]);
  end;

begin
  { E7 ACCEPT: the documented example responses (zerobounce.net/docs, as the
    SDKs' fixtures carry them) still parse, nulls included. }
  Missed := '';
  Emails[0].Email := 'valid@example.com';
  Emails[0].Ip := '';
  FillChar(Params, SizeOf(Params), 0);
  Usage := '{"total":10,"status_valid":10,"start_date":"1/12/2010","end_date":"12/1/2030"';
  for I := Low(USAGE_FIELDS) to High(USAGE_FIELDS) do
    Usage := Usage + ',"' + USAGE_FIELDS[I] + '":0';
  Usage := Usage + '}';
  try
    UseDefaultUrls;
    ZBInitialize('documented');
    Serve('{"Credits":"123456"}');
    try AssertEquals(123456, ZbGetCredits); except on E: Exception do Fail('credits', E); end;
    Serve('{"Credits":"-1"}');
    try AssertEquals(-1, ZbGetCredits); except on E: Exception do Fail('credits -1', E); end;
    { Credits as a JSON integer: zerobounce.net's own getcredits example,
      verbatim, and the ends of the Integer range. }
    Serve('{"Credits":2375323}');
    try AssertEquals(2375323, ZbGetCredits); except on E: Exception do Fail('credits 2375323', E); end;
    Serve('{"Credits":-1}');
    try AssertEquals(-1, ZbGetCredits); except on E: Exception do Fail('credits int -1', E); end;
    Serve('{"Credits":2147483647}');
    try AssertEquals(2147483647, ZbGetCredits); except on E: Exception do Fail('credits max', E); end;
    Serve('{"Credits":-2147483648}');
    try AssertEquals(Low(Integer), ZbGetCredits); except on E: Exception do Fail('credits min', E); end;
    Serve(Usage);
    try AssertEquals(10, ZbGetApiUsage.Total); except on E: Exception do Fail('usage', E); end;
    Serve('{"found":true,"active_in_days":"180"}');
    try AssertEquals(180, ZbActivityData('a@example.com')); except on E: Exception do Fail('activity', E); end;
    Serve('{"found":false,"active_in_days":null}');
    try AssertEquals(-1, ZbActivityData('a@example.com')); except on E: Exception do Fail('activity null', E); end;
    Serve(ROW);
    try AssertEquals('valid', ZbValidateEmail('a@example.com').Status); except on E: Exception do Fail('validate', E); end;
    Serve(NULL_ROW);
    try AssertEquals('invalid', ZbValidateEmail('a@example.com').Status); except on E: Exception do Fail('validate nulls', E); end;
    Serve('{"Message":"Greylist validation still in progress. Please try again later."}');
    try ZbValidateEmail('a@example.com'); except on E: Exception do Fail('greylist', E); end;
    Serve('{"email_batch":[' + ROW + '],"errors":[{"error":"Mock error message","email_address":"invalid@example.com"}]}');
    try AssertEquals(1, ZbBatchValidateEmails(Emails).ErrorsLength); except on E: Exception do Fail('batch', E); end;
    Serve('{"email_batch":[],"errors":[{"error":"Mock error message","email_address":"invalid@example.com"}]}');
    try ZbBatchValidateEmails(Emails); except on E: Exception do Fail('batch errors only', E); end;
    Serve('{"email_batch":[' + ROW + '],"errors":[]}');
    try ZbBatchValidateEmails(Emails); except on E: Exception do Fail('batch no errors', E); end;
    Serve('{"success":true,"message":"File Accepted","file_name":"emails2.txt",' +
      '"file_id":"e90e9b1d-8dc7-40eb-a7d9-999d52086a56"}');
    try ZbBulkValidationFileSubmit('email', Params); except on E: Exception do Fail('sendfile', E); end;
    Serve(STATUS_OK);
    try ZbBulkValidationFileStatusCheck('fid'); except on E: Exception do Fail('filestatus', E); end;
    Serve(STATUS_DELETED);
    try ZbBulkValidationFileStatusCheck('fid'); except on E: Exception do Fail('filestatus deleted', E); end;
    Serve('{"success":true,"message":"File Deleted","file_name":"emails2.txt",' +
      '"file_id":"e90e9b1d-8dc7-40eb-a7d9-999d52086a56"}');
    try ZbBulkValidationResultDelete('fid'); except on E: Exception do Fail('deletefile', E); end;
    Serve('{"email":"john.doe@example.com","email_confidence":"high","domain":"",' +
      '"company_name":"Internet Assigned Numbers Authority","did_you_mean":"","failure_reason":""}');
    try ZbFindEmailByDomain('example.com', 'A', 'B', 'C'); except on E: Exception do Fail('finder', E); end;
    Serve('{"domain":"example.com","company_name":"","format":"first.last","confidence":"high",' +
      '"did_you_mean":"","failure_reason":"","other_domain_formats":[{"format":"first_last",' +
      '"confidence":"high"},{"format":"first","confidence":"medium"}]}');
    try ZbDomainSearchByDomain('example.com'); except on E: Exception do Fail('domain search', E); end;
  finally
    UseDefaultUrls;
  end;
  AssertEquals('documented examples that did not parse', '', Missed);
end;

{ -- E7 / X1: every nested value of every example is type-checked -------- }

type
  TTypedExample = record
    Call, Body: String;
  end;

const
  { Every documented example answer a typed call parses: copied verbatim from
    zerobounce.net/docs (the credit balance, validate, file status, send file
    and delete file pages), and the repo's own fixtures for the answers the
    site gives no success example of. }
  TYPED_EXAMPLES: array[0..19] of TTypedExample = (
    (Call: 'credits'; Body: '{"Credits":2375323}'),
    (Call: 'credits'; Body: '{"Credits":"-1"}'),
    (Call: 'validate'; Body: '{'#10'      "address": "john.doe@zerobounce.net",'#10'      "status": "valid",'#10 +
      '      "sub_status": "",'#10'      "free_email": false,'#10'      "catchall_domain": true,'#10 +
      '      "did_you_mean": null,'#10'      "account": "johndoe",'#10'      "domain": "zerobounce.net",'#10 +
      '      "domain_age_days": "3431",'#10'      "active_in_days": "30",'#10 +
      '      "active_first_seen": "2026-02-25",'#10'      "smtp_provider": "g-suite",'#10 +
      '      "mx_found": "true",'#10'      "mx_record": "aspmx.l.google.com",'#10 +
      '      "firstname": "dan",'#10'      "lastname": "cotet",'#10'      "gender": "male",'#10 +
      '      "country": null,'#10'      "region": null,'#10'      "city": null,'#10'      "zipcode": null,'#10 +
      '      "processed_at": "2026-06-18 07:05:00.033"'#10'  }'),
    (Call: 'validate'; Body: '{"address":"a@example.com","Message":"Greylisted email, we will retry"}'),
    (Call: 'validatepost'; Body: '{"address":"a@example.com","status":"valid","sub_status":"","free_email":false,' +
      '"catchall_domain":false,"domain_age_days":"9692","mx_found":"true","firstname":"zero"}'),
    (Call: 'batch'; Body: '{'#10'      "email_batch": ['#10'          {'#10 +
      '              "address": "john.doe@zerobounce.net",'#10'              "status": "valid",'#10 +
      '              "sub_status": "",'#10'              "free_email": false,'#10'              "catchall_domain": true,'#10 +
      '              "did_you_mean": null,'#10'              "account": "johndoe",'#10'              "domain": "zerobounce.net",'#10 +
      '              "domain_age_days": "3431",'#10'              "active_in_days": "30",'#10 +
      '              "active_first_seen": "2026-02-25",'#10'              "smtp_provider": "g-suite",'#10 +
      '              "mx_found": "true",'#10'              "mx_record": "aspmx.l.google.com",'#10 +
      '              "firstname": "dan",'#10'              "lastname": "cotet",'#10'              "gender": "male",'#10 +
      '              "country": null,'#10'              "region": null,'#10'              "city": null,'#10'              "zipcode": null,'#10 +
      '              "processed_at": "2026-06-18 07:05:00.033"'#10'          },'#10 +
      '          {'#10'              "address": "invalid@example.com",'#10'              "status": "invalid",'#10 +
      '              "sub_status": "mailbox_not_found",'#10'              "free_email": false,'#10 +
      '              "did_you_mean": null,'#10'              "account": null,'#10'              "domain": null,'#10 +
      '              "domain_age_days": "9692",'#10'              "active_in_days": "365",'#10 +
      '              "active_first_seen": "2026-02-25",'#10'              "smtp_provider": "example",'#10 +
      '              "mx_found": "true",'#10'              "mx_record": "mx.example.com",'#10'              "catchall_domain": false,'#10 +
      '              "firstname": "zero",'#10'              "lastname": "bounce",'#10'              "gender": "male",'#10 +
      '              "country": null,'#10'              "region": null,'#10'              "city": null,'#10'              "zipcode": null,'#10 +
      '              "processed_at": "2020-09-17 17:43:11.830"'#10'          },'#10 +
      '          {'#10'              "address": "disposable@example.com",'#10'              "status": "do_not_mail",'#10 +
      '              "sub_status": "disposable",'#10'              "free_email": false,'#10'              "did_you_mean": null,'#10 +
      '              "account": null,'#10'              "domain": null,'#10'              "domain_age_days": "9692",'#10 +
      '              "active_in_days": "365",'#10'              "active_first_seen": "2026-02-25",'#10 +
      '              "smtp_provider": "example",'#10'              "mx_found": "true",'#10'              "mx_record": "mx.example.com",'#10 +
      '              "catchall_domain": false,'#10'              "firstname": "zero",'#10'              "lastname": "bounce",'#10 +
      '              "gender": "male",'#10'              "country": null,'#10'              "region": null,'#10'              "city": null,'#10 +
      '              "zipcode": null,'#10'              "processed_at": "2020-09-17 17:43:11.830"'#10'          }'#10 +
      '      ],'#10'      "errors": []'#10'  }'),
    (Call: 'batch'; Body: '{"email_batch":[{"address":"valid@example.com","status":"valid","sub_status":"",' +
      '"free_email":false,"did_you_mean":null,"account":null,"domain":null,"domain_age_days":"9692",' +
      '"smtp_provider":"example","catchall_domain":false,"mx_found":"true","mx_record":"mx.example.com",' +
      '"firstname":"zero","lastname":"bounce","gender":"male","country":"United States",' +
      '"region":"Florida","city":"West Palm Beach","zipcode":"33401",' +
      '"processed_at":"2023-03-23 13:30:28.105"}],' +
      '"errors":[{"error":"Mock error message","email_address":"invalid@example.com"}]}'),
    (Call: 'send'; Body: '{'#10'      "success": true,'#10'      "message": "File Accepted",'#10 +
      '      "file_name": "Your file name.csv",'#10 +
      '      "file_id": "aaaaaaaa-zzzz-xxxx-yyyy-5003727fffff"'#10'    }'),
    (Call: 'status'; Body: '{'#10'    "success": true,'#10'    "file_id": "aaaaaaaa-zzzz-xxxx-yyyy-5003727fffff",'#10 +
      '    "file_name": "Your file name.csv",'#10'    "upload_date": "2023-04-28T15:25:41Z",'#10 +
      '    "file_status": "Complete",'#10'    "file_phase_2_status": "Complete",'#10 +
      '    "complete_percentage": "100%",'#10 +
      '    "return_url": "Your return URL if provided when calling sendfile API"'#10'  }'),
    (Call: 'delete'; Body: '{'#10'    "success": true,'#10'    "message": "File Deleted",'#10'    "file_name": "test2",'#10 +
      '    "file_id": "b222a0fd-90d5-416c-8f1a-9cc3851fc823"'#10'  }'),
    (Call: 'scoringsend'; Body: '{'#10'          "success": true,'#10'          "message": "File Accepted",'#10 +
      '          "file_name": "Your file name.csv",'#10 +
      '          "file_id": "aaaaaaaa-zzzz-xxxx-yyyy-5003727fffff"'#10'      }'),
    (Call: 'scoringstatus'; Body: '{'#10'          "success": true,'#10 +
      '          "file_id": "aaaaaaaa-zzzz-xxxx-yyyy-5003727fffff",'#10 +
      '          "file_name": "Your file name.csv",'#10'          "upload_date": "2023-04-28T15:25:41Z",'#10 +
      '          "file_status": "Complete",'#10'          "complete_percentage": "100%",'#10 +
      '          "return_url": "Your return URL if provided when calling sendfile API"'#10'      }'),
    (Call: 'scoringdelete'; Body: '{'#10'        "success": true,'#10'        "message": "File Deleted",'#10 +
      '        "file_name": "test2",'#10'        "file_id": "b222a0fd-90d5-416c-8f1a-9cc3851fc823"'#10'    }'),
    (Call: 'usage'; Body: '{"total":10,"status_valid":10,"status_invalid":0,"sub_status_toxic":0,' +
      '"start_date":"1/12/2010","end_date":"12/1/2030"}'),
    (Call: 'usage'; Body: '{'#10'      "total": 120,'#10'      "status_valid": 17,'#10'      "status_invalid": 69,'#10 +
      '      "status_catch_all": 9,'#10'      "status_do_not_mail": 16,'#10'      "status_spamtrap": 0,'#10'      "status_unknown": 6,'#10 +
      '      "sub_status_toxic": 0,'#10'      "sub_status_disposable": 1,'#10'      "sub_status_role_based": 1,'#10 +
      '      "sub_status_possible_trap": 0,'#10'      "sub_status_global_suppression": 14,'#10'      "sub_status_timeout_exceeded": 0,'#10 +
      '      "sub_status_mail_server_temporary_error": 0,'#10'      "sub_status_mail_server_did_not_respond": 0,'#10 +
      '      "sub_status_greylisted": 6,'#10'      "sub_status_antispam_system": 0,'#10'      "sub_status_does_not_accept_mail": 27,'#10 +
      '      "sub_status_exception_occurred": 0,'#10'      "sub_status_failed_syntax_check": 20,'#10 +
      '      "sub_status_mailbox_not_found": 12,'#10'      "sub_status_unroutable_ip_address": 0,'#10'      "sub_status_possible_typo": 0,'#10 +
      '      "sub_status_no_dns_entries": 10,'#10'      "sub_status_role_based_catch_all": 0,'#10 +
      '      "sub_status_mailbox_quota_exceeded": 0,'#10'      "sub_status_forcible_disconnect": 0,'#10 +
      '      "sub_status_failed_smtp_connection": 0,'#10'      "sub_status_leading_period_removed": 0,'#10 +
      '      "sub_status_alias_address": 2,'#10'      "sub_status_mx_forward": 0,'#10'      "sub_status_alternate": 0,'#10 +
      '      "sub_status_blocked": 0,'#10'      "sub_status_allowed": 0,'#10'      "start_date": "1/1/2023",'#10'      "end_date": "1/30/2024"'#10'    }'),
    (Call: 'status'; Body: '{'#10'    "success": true,'#10'    "file_id": "aaaaaaaa-zzzz-xxxx-yyyy-5003727fffff",'#10 +
      '    "file_name": "Your file name.csv",'#10'    "upload_date": "2023-04-28T15:25:41Z",'#10 +
      '    "file_status": "Complete",'#10'    "file_phase_2_status": "N/A",'#10 +
      '    "complete_percentage": "100%",'#10 +
      '    "return_url": "Your return URL if provided when calling sendfile API"'#10'  }'),
    (Call: 'activity'; Body: '{"found":true,"active_in_days":"180"}'),
    (Call: 'score'; Body: '{"email":"a@example.com","score":10}'),
    (Call: 'find'; Body: '{"email":"john.doe@example.com","email_confidence":"high","domain":"",' +
      '"company_name":"Internet Assigned Numbers Authority","did_you_mean":"","failure_reason":""}'),
    (Call: 'domain'; Body: '{"domain":"example.com","company_name":"","format":"first.last","confidence":"high",' +
      '"did_you_mean":"","failure_reason":"","other_domain_formats":[{"format":"first_last",' +
      '"confidence":"high"},{"format":"first","confidence":"medium"}]}'));

{ Runs the typed call Call against the mocked body: '' for a result, else
  what OutcomeOf reports. }
function RunTypedExample(const Call: String): String;
var
  Emails: array[0..0] of TZbEmailAndIp;
  Params: TZbBulkParams;
begin
  Emails[0].Email := 'valid@example.com';
  Emails[0].Ip := '';
  FillChar(Params, SizeOf(Params), 0);
  Params.EmailAddressColumn := 1;
  Result := '';
  try
    if Call = 'credits' then ZbGetCredits
    else if Call = 'validate' then ZbValidateEmail('a@example.com')
    else if Call = 'validatepost' then CallTransport(tpFormPost)
    else if Call = 'batch' then ZbBatchValidateEmails(Emails)
    else if Call = 'send' then ZbBulkValidationFileSubmit('email', Params)
    else if Call = 'status' then ZbBulkValidationFileStatusCheck('fid')
    else if Call = 'delete' then ZbBulkValidationResultDelete('fid')
    else if Call = 'scoringsend' then ZbAiScoringFileSubmit('email', Params)
    else if Call = 'scoringstatus' then ZbAiScoringFileStatusCheck('fid')
    else if Call = 'scoringdelete' then ZbAiScoringResultDelete('fid')
    else if Call = 'usage' then ZbGetApiUsage
    else if Call = 'activity' then ZbActivityData('a@example.com')
    else if Call = 'score' then ZbScoreEmail('a@example.com')
    else if Call = 'find' then ZbFindEmailByDomain('example.com', 'A', 'B', 'C')
    else if Call = 'domain' then ZbDomainSearchByDomain('example.com')
    else raise Exception.Create('no example call ' + Call);
  except on E: Exception do
    Result := OutcomeOf(E);
  end;
end;

{ The K-th value below Root in a pre-order walk (objects' members and
  arrays' items; Root itself not counted), with its parent, its key ('' for
  an array item), its index in the parent and its path. Counter counts the
  values seen; Want < 0 only counts them. }
function FindNestedSlot(Node: TJSONData; const Path: String; var Counter: Integer; Want: Integer;
  out Parent: TJSONData; out Key: String; out Index: Integer; out Found: TJSONData; out FoundPath: String): Boolean;
var
  I: Integer;
  Child: TJSONData;
  ChildKey, ChildPath: String;
begin
  Result := False;
  if not (Node.JSONType in [jtObject, jtArray]) then
    Exit;
  for I := 0 to Node.Count - 1 do
  begin
    Child := Node.Items[I];
    if Node.JSONType = jtObject then
    begin
      ChildKey := TJSONObject(Node).Names[I];
      ChildPath := Path + '.' + ChildKey;
    end
    else
    begin
      ChildKey := '';
      ChildPath := Path + '[' + IntToStr(I) + ']';
    end;
    if Counter = Want then
    begin
      Parent := Node;
      Key := ChildKey;
      Index := I;
      Found := Child;
      FoundPath := ChildPath;
      Exit(True);
    end;
    Inc(Counter);
    if FindNestedSlot(Child, ChildPath, Counter, Want, Parent, Key, Index, Found, FoundPath) then
      Exit(True);
  end;
end;

{ The JSON type a value has, with integers and fractions apart. }
function NestedKind(Data: TJSONData): String;
begin
  if Data.JSONType = jtNumber then
  begin
    if Data is TJSONFloatNumber then
      Result := 'float'
    else
      Result := 'int';
  end
  else
    Result := IntToStr(Ord(Data.JSONType));
end;

procedure TTestOffline.TestEveryNestedValueOfAnExampleIsTypeChecked;
const
  REPLACEMENTS: array[0..6] of String = ('null', 'true', '5', '5.5', '"x"', '[]', '{}');
var
  E, K, R, Counter, Slots, Index, Checked: Integer;
  Root, Copy, Parent, Found, Value: TJSONData;
  Key, FoundPath, Outcome, Missed: String;
  Greylist, Required, AlsoTakes, ExpectOk: Boolean;
begin
  { Standard section 3: a value of another JSON type than the documented
    one, at any path of an example (a nested object, an array item, a batch
    row, a row's field), is an API error with status 200. null is taken only
    for an optional object field; an array item that is null is a wrong type
    too. Credits and a score also take a JSON integer. }
  Missed := '';
  Checked := 0;
  try
    UseDefaultUrls;
    ZBInitialize('nested-sweep');
    for E := Low(TYPED_EXAMPLES) to High(TYPED_EXAMPLES) do
    begin
      ZBMockResponse(200, TYPED_EXAMPLES[E].Body, 'application/json');
      Outcome := RunTypedExample(TYPED_EXAMPLES[E].Call);
      if Outcome <> '' then
      begin
        Missed := Missed + Format('example %d does not parse (%s); ', [E, Outcome]);
        Continue;
      end;
      Root := GetJSON(TYPED_EXAMPLES[E].Body);
      try
        Greylist := TJSONObject(Root).IndexOfName('Message') >= 0;
        Slots := 0;
        FindNestedSlot(Root, '$', Slots, -1, Parent, Key, Index, Found, FoundPath);
        for K := 0 to Slots - 1 do
          for R := Low(REPLACEMENTS) to High(REPLACEMENTS) do
          begin
            Copy := Root.Clone;
            try
              Counter := 0;
              FindNestedSlot(Copy, '$', Counter, K, Parent, Key, Index, Found, FoundPath);
              Value := GetJSON(REPLACEMENTS[R]);
              { Same type, or a null in the example (its type is not shown
                there): nothing to check. }
              if (Found.JSONType = jtNull) or (NestedKind(Found) = NestedKind(Value)) then
              begin
                Value.Free;
                Continue;
              end;
              if Greylist then
                Required := Key = 'Message'
              else
                Required := (Key = 'Credits') or (Key = 'address') or (Key = 'status');
              { activity's found is not read: ZbActivityData returns
                active_in_days only. }
              if Key = 'found' then
              begin
                Value.Free;
                Continue;
              end;
              AlsoTakes := (((Key = 'Credits') or (Key = 'score') or
                ((Key = 'active_in_days') and (TYPED_EXAMPLES[E].Call = 'activity'))) and
                (NestedKind(Value) = 'int')) or
                ((Key = 'message') and (Value.JSONType = jtArray));
              ExpectOk := ((Value.JSONType = jtNull) and (Key <> '') and not Required) or AlsoTakes;
              if Parent.JSONType = jtObject then
                TJSONObject(Parent).Elements[Key] := Value
              else
                TJSONArray(Parent).Items[Index] := Value;
              ZBMockResponse(200, Copy.AsJSON, 'application/json');
              Outcome := RunTypedExample(TYPED_EXAMPLES[E].Call);
              Inc(Checked);
              if (ExpectOk and (Outcome <> '')) or (not ExpectOk and (Outcome <> 'E200')) then
                Missed := Missed + Format('example %d %s = %s (%s); ',
                  [E, FoundPath, REPLACEMENTS[R], IfThen(Outcome = '', 'accepted', Outcome)]);
            finally
              Copy.Free;
            end;
          end;
      finally
        Root.Free;
      end;
    end;
  finally
    UseDefaultUrls;
  end;
  { 20 examples, about 540 substitutions when this was written. }
  AssertTrue(Format('only %d substitutions', [Checked]), Checked >= 500);
  AssertEquals('nested values of the wrong type that a typed call took', '', Missed);
end;

{ C: a finder or domain-search body whose only keys are message keys is an
  error with status 200, whatever the message value. }
procedure TTestOffline.TestAMessageOnlyFinderOrDomainBodyIsAnErrorWhateverItsValue;
const
  BODIES: array[0..5] of String = (
    '{"message":"Invalid API key"}', '{"message":""}', '{"message":null}',
    '{"message":["First","Second"]}', '{"Message":"Dead key"}', '{"detail":"  "}');
var
  B, C, Checked: Integer;
  Missed: String;
begin
  Missed := '';
  Checked := 0;
  try
    UseDefaultUrls;
    ZBInitialize('message-only-key');
    for B := Low(BODIES) to High(BODIES) do
    begin
      ZBMockResponse(200, BODIES[B], 'application/json');
      for C := 0 to 3 do
      begin
        Inc(Checked);
        try
          case C of
            0: ZbFindEmailByDomain('example.com', 'A', 'B', 'C');
            1: ZbFindEmailByCompanyName('Example', 'A', 'B');
            2: ZbDomainSearchByDomain('example.com');
            3: ZbDomainSearchByCompanyName('Example');
          end;
          Missed := Missed + Format('call %d took %s as an answer; ', [C, BODIES[B]]);
        except
          on E: Exception do
            if not ((E is ZbException) and (ZbException(E).StatusCode = 200)) then
              Missed := Missed + Format('call %d on %s: %s; ', [C, BODIES[B], E.Message]);
        end;
      end;
    end;
  finally
    UseDefaultUrls;
  end;
  AssertEquals('finder and domain-search calls', 24, Checked);
  AssertEquals('message-only bodies that a finder or domain search did not refuse with status 200', '', Missed);
end;

{ standard B: a missing optional field reads exactly like a null one. Every
  key of every documented example is removed in turn (top level, nested
  objects and batch rows); each call without the key that is not required
  must still be accepted. Required: Credits, address, status, and Message in
  a greylist answer. }
procedure TTestOffline.TestEveryNonRequiredKeyOfAnExampleMayBeMissing;
var
  E, K, Counter, Slots, Index, Checked: Integer;
  Root, Copy, Parent, Found: TJSONData;
  Key, FoundPath, Outcome, Missed: String;
  Greylist, Required: Boolean;
begin
  Missed := '';
  Checked := 0;
  try
    UseDefaultUrls;
    ZBInitialize('missing-key-sweep');
    for E := Low(TYPED_EXAMPLES) to High(TYPED_EXAMPLES) do
    begin
      Root := GetJSON(TYPED_EXAMPLES[E].Body);
      try
        Greylist := TJSONObject(Root).IndexOfName('Message') >= 0;
        Slots := 0;
        FindNestedSlot(Root, '$', Slots, -1, Parent, Key, Index, Found, FoundPath);
        for K := 0 to Slots - 1 do
        begin
          Copy := Root.Clone;
          try
            Counter := 0;
            FindNestedSlot(Copy, '$', Counter, K, Parent, Key, Index, Found, FoundPath);
            if (Parent = nil) or (Parent.JSONType <> jtObject) or (Key = '') then
              Continue;
            if Greylist then
              Required := Key = 'Message'
            else
              Required := (Key = 'Credits') or (Key = 'address') or (Key = 'status');
            if Required then
              Continue;
            TJSONObject(Parent).Delete(TJSONObject(Parent).IndexOfName(Key));
            ZBMockResponse(200, Copy.AsJSON, 'application/json');
            Outcome := RunTypedExample(TYPED_EXAMPLES[E].Call);
            Inc(Checked);
            if Outcome <> '' then
              Missed := Missed + Format('example %d without %s (%s); ', [E, FoundPath, Outcome]);
          finally
            Copy.Free;
          end;
        end;
      finally
        Root.Free;
      end;
    end;
  finally
    UseDefaultUrls;
  end;
  AssertTrue(Format('only %d keys removed', [Checked]), Checked >= 40);
  AssertEquals('missing optional fields that a call refused', '', Missed);
end;

{ standard B/E3: a message-only list is the error text, one item per line
  (joined with a line feed), with the status 200. Removing the join, or
  taking only the first item, fails this test. }
procedure TTestOffline.TestAMessageOnlyListIsJoinedWithALineFeed;
begin
  try
    UseDefaultUrls;
    ZBInitialize('message-list-key');
    ZBMockResponse(200, '{"message":["First error","Second error"]}', 'application/json');
    try
      ZbFindEmailByDomain('example.com', 'A', 'B', 'C');
      AssertTrue('a message-only list was taken as an answer', False);
    except
      on E: Exception do
      begin
        AssertTrue('error type', E is ZbException);
        AssertEquals('status', 200, ZbException(E).StatusCode);
        AssertEquals('joined text', 'Http Error: First error' + #10 + 'Second error', E.Message);
      end;
    end;
    ZBMockResponse(200, '{"Message":["Only one"]}', 'application/json');
    try
      ZbDomainSearchByDomain('example.com');
      AssertTrue('a message-only list was taken as an answer', False);
    except
      on E: Exception do
        AssertEquals('single item text', 'Http Error: Only one', E.Message);
    end;
  finally
    UseDefaultUrls;
  end;
end;

{ E: each marker of the HTML check (<!doctype html, <html, <head, <body), on
  its own, in a body served as text/csv, is an HTML page: each download
  refuses it with its status. }
procedure ExpectHtmlMarkerRefused(const Name: String; E: Exception);
begin
  if not IsDownloadCall(Name) then
    Exit;
  if (E = nil) or not (E is ZbException) or (ZbException(E).StatusCode <> 200) then
    SweepMissed := SweepMissed + Name + ' (not refused with status 200); ';
end;

procedure TTestOffline.TestEveryHtmlSniffMarkerRefusesADownloadServedAsCsv;
const
  MARKERS: array[0..3] of String = ('<!DOCTYPE html>', '<html>', '<head>', '<body>');
var
  M: Integer;
  Missed: String;
begin
  Missed := '';
  try
    for M := Low(MARKERS) to High(MARKERS) do
    begin
      UseDefaultUrls;
      ZBInitialize('html-marker-key');
      ZbWarmupInitialize('html-marker-warmup-key');
      ZBMockResponse(200, 'Access denied by proxy ' + MARKERS[M], 'text/csv');
      SweepEveryPublicCall(@ExpectHtmlMarkerRefused);
      if SweepMissed <> '' then
        Missed := Missed + Format('[%s] %s', [MARKERS[M], SweepMissed]);
    end;
  finally
    UseDefaultUrls;
  end;
  AssertEquals('downloads that took an HTML page served as text/csv', '', Missed);
end;

procedure ExpectDeadKeyError(const Name: String; E: Exception);
begin
  if Copy(Name, 1, 2) = 'ZB' then
    Exit;
  ExpectKeyMasked(Name, E);
end;

procedure TTestOffline.TestADeadKeyOn200IsAnErrorOnEveryCall;
const
  BODIES: array[0..2] of String = (
    '{"error":"Invalid API key or your account ran out of credits"}',
    '{"error_message":"Invalid API key or your account ran out of credits"}',
    '{"Error":"Invalid API key or your account ran out of credits"}');
var
  I: Integer;
  Missed: String;
begin
  { E2: the three dead-key spellings the API answers with on an HTTP 200,
    over every public request function (the sendfile family of uploads, the
    S3/SFTP jobs, Inbox Placement, Warmup and the raw-JSON calls included). }
  Missed := '';
  try
    for I := Low(BODIES) to High(BODIES) do
    begin
      UseDefaultUrls;
      ZBInitialize('dead-key-sweep');
      ZbWarmupInitialize('dead-key-sweep-warmup');
      SweepStatus := 200;
      ZBMockResponse(200, BODIES[I], 'application/json');
      SweepEveryPublicCall(@ExpectDeadKeyError);
      if SweepMissed <> '' then
        Missed := Missed + Format('[%s] %s', [BODIES[I], SweepMissed]);
    end;
  finally
    UseDefaultUrls;
  end;
  AssertEquals('calls that took a dead-key body as a result', '', Missed);
end;


procedure TTestOffline.TestTheFoldReadsEveryCaseOfALetterTheTablesMiss;
const
  SCHWA = #$D3#$99;
  CAPITAL_SCHWA = #$D3#$98;
  DOT = #$CC#$87;
var
  Secret: String;

  procedure Masked(const What, Echo: String);
  begin
    AssertEquals(What, 'echo [REDACTED] end', ZbMaskSecret('echo [' + Echo + '] end', Secret));
  end;

  procedure Kept(const What, Echo: String);
  begin
    AssertEquals(What, 'echo [' + Echo + '] end', ZbMaskSecret('echo [' + Echo + '] end', Secret));
  end;

begin
  { Cyrillic schwa: the tables have no entry for it, the capital is U+04D8. }
  Secret := 'k' + SCHWA + '-0001';
  Masked('schwa as itself', 'k' + SCHWA + '-0001');
  Masked('schwa upper-cased', 'K' + CAPITAL_SCHWA + '-0001');
  Masked('schwa, the K alone upper-cased', 'K' + SCHWA + '-0001');
  Masked('schwa, the schwa alone upper-cased', 'k' + CAPITAL_SCHWA + '-0001');
  Kept('another letter', 'k-0001');
  Secret := 'K' + CAPITAL_SCHWA + '-0001';
  Masked('a capital schwa against a small one', 'k' + SCHWA + '-0001');
  { What the tables already did still holds. U+0130, as a plain i and as i
    with a dot above. }
  Secret := 'pass' + Utf8Of($130) + 'word-7';
  Masked('U+0130 as a plain i', 'passiword-7');
  Masked('U+0130 as i and a dot', 'passi' + DOT + 'word-7');
  Masked('U+0130 as I and a dot, upper case', 'PASSI' + DOT + 'WORD-7');
  { The sharp s as SS, and the dotless i and the micro sign. }
  Secret := 'stra' + Utf8Of($DF) + 'e-pass-8';
  Masked('sharp s as SS', 'STRASSE-PASS-8');
  Secret := 'stra' + Utf8Of($1E9E) + 'e-pass-8';
  Masked('capital sharp s as ss', 'strasse-pass-8');
  Secret := 'pass' + Utf8Of($131) + 'word-7';
  Masked('dotless i as i', 'passiword-7');
  Masked('dotless i as I', 'PASSIWORD-7');
  Secret := 'passiword-7';
  Masked('i as a dotless i', 'pass' + Utf8Of($131) + 'word-7');
  Secret := 'a' + Utf8Of($B5) + 'b-1';
  Masked('micro sign as Greek mu', 'a' + Utf8Of($3BC) + 'b-1');
  Masked('micro sign as capital Greek mu', 'A' + Utf8Of($39C) + 'B-1');
  Secret := 'a' + Utf8Of($3BC) + 'b-1';
  Masked('Greek mu as the micro sign', 'a' + Utf8Of($B5) + 'b-1');
  { Letters the tables miss that upper-case to something else: the long s
    with a dot above, and the curly beta. }
  Secret := 'a' + Utf8Of($1E9B) + 'b-2';
  Masked('long s with a dot as S with a dot', 'A' + Utf8Of($1E60) + 'B-2');
  Masked('long s with a dot as s with a dot', 'a' + Utf8Of($1E61) + 'b-2');
  Secret := 'a' + Utf8Of($3D0) + 'b-3';
  Masked('curly beta as capital beta', 'A' + Utf8Of($392) + 'B-3');
  Masked('curly beta as beta', 'a' + Utf8Of($3B2) + 'b-3');
  { Outside the first plane: Deseret. }
  Secret := 'a' + Utf8Of($10428) + 'b-4';
  Masked('Deseret small as capital', 'A' + Utf8Of($10400) + 'B-4');
  { Folding does not depend on the locale, and a letter is not another one. }
  Secret := 'abe-5';
  Kept('Latin e and Cyrillic ie are not one letter', 'ab' + #$D0#$B5 + '-5');
end;

procedure TTestOffline.TestLigaturesAndHangulFoldLikeTheirSpelledOutForms;
const
  LIGATURES: array[0..6] of String = ('ff', 'fi', 'fl', 'ffi', 'ffl', 'st', 'st');
var
  Secret: String;
  I, Syllable: Integer;
  Jamo, Syllables: String;

  procedure Masked(const What, Echo: String);
  begin
    AssertEquals(What, 'echo [REDACTED] end', ZbMaskSecret('echo [' + Echo + '] end', Secret));
  end;

  procedure Kept(const What, Echo: String);
  begin
    AssertEquals(What, 'echo [' + Echo + '] end', ZbMaskSecret('echo [' + Echo + '] end', Secret));
  end;

  { What NFD makes of a Hangul syllable. }
  function Decomposed(Value: Integer): String;
  var
    Index: Integer;
  begin
    Index := Value - $AC00;
    Result := Utf8Of($1100 + Index div 588) + Utf8Of($1161 + (Index mod 588) div 28);
    if Index mod 28 <> 0 then
      Result := Result + Utf8Of($11A7 + Index mod 28);
  end;

begin
  { U+FB00 to U+FB06. }
  for I := Low(LIGATURES) to High(LIGATURES) do
  begin
    Secret := 'key-' + Utf8Of($FB00 + I) + '-' + IntToStr(I);
    Masked('U+FB0' + IntToStr(I) + ' spelled out', 'key-' + LIGATURES[I] + '-' + IntToStr(I));
    Masked('U+FB0' + IntToStr(I) + ' spelled out, upper case', 'KEY-' + UpperCase(LIGATURES[I]) + '-' + IntToStr(I));
    Masked('U+FB0' + IntToStr(I) + ' as itself', Secret);
    Secret := 'key-' + LIGATURES[I] + '-' + IntToStr(I);
    Masked('U+FB0' + IntToStr(I) + ' in the echo', 'key-' + Utf8Of($FB00 + I) + '-' + IntToStr(I));
    Masked('U+FB0' + IntToStr(I) + ' in the echo, spelled upper case', 'KEY-' + UpperCase(LIGATURES[I]) + '-' + IntToStr(I));
  end;
  Secret := 'key-' + Utf8Of($FB00) + '-x';
  Kept('ff is not fi', 'key-fi-x');
  { U+0149 upper-cases to U+02BC and N. }
  Secret := 'a' + Utf8Of($149) + '-77';
  Masked('U+0149 upper case', 'A' + Utf8Of($2BC) + 'N-77');
  Masked('U+0149 spelled out', 'a' + Utf8Of($2BC) + 'n-77');
  Secret := 'a' + Utf8Of($2BC) + 'n-77';
  Masked('U+0149 in the echo', 'a' + Utf8Of($149) + '-77');
  { U+0345 upper-cases to a capital iota. }
  Secret := 'ab' + Utf8Of($345) + 'cd-3';
  Masked('U+0345 as a capital iota', 'AB' + Utf8Of($399) + 'CD-3');
  Masked('U+0345 as an iota', 'ab' + Utf8Of($3B9) + 'cd-3');
  Masked('U+0345 as itself', Secret);
  Secret := 'ab' + Utf8Of($3B9) + 'cd-3';
  Masked('an iota in the echo as U+0345', 'ab' + Utf8Of($345) + 'cd-3');
  { Combining marks are kept: a text without one is another text. }
  Secret := 'ab' + Utf8Of($301) + 'cd-3';
  Kept('an acute is kept', 'abcd-3');
  Masked('an acute is matched', 'ab' + Utf8Of($301) + 'cd-3');

  { Hangul: the syllable and its jamo are one text. }
  Jamo := Utf8Of($1112) + Utf8Of($1161) + Utf8Of($11AB);
  Secret := 'pw-' + Utf8Of($D55C) + '-5';
  AssertEquals('the syllable is U+D55C', Jamo, Decomposed($D55C));
  Masked('the syllable as its three jamo', 'pw-' + Jamo + '-5');
  Masked('the syllable as itself', Secret);
  Secret := 'pw-' + Jamo + '-5';
  Masked('three jamo as the syllable', 'pw-' + Utf8Of($D55C) + '-5');
  Secret := 'pw-' + Utf8Of($D55C) + '-5';
  Kept('another syllable', 'pw-' + Utf8Of($D558) + '-5');
  { A syllable with no final consonant has two jamo. }
  Secret := 'pw-' + Utf8Of($AC00) + '-6';
  Masked('a syllable with no final', 'pw-' + Utf8Of($1100) + Utf8Of($1161) + '-6');
  { The first and the last syllable, and a long run (the folded text is
    longer than the one it came from). }
  Secret := Utf8Of($AC00) + Utf8Of($D7A3);
  Masked('the first and the last syllable', Decomposed($AC00) + Decomposed($D7A3));
  Syllables := '';
  Jamo := '';
  for I := 0 to 39 do
  begin
    Syllable := $AC00 + (I * 1009) mod 11172;
    Syllables := Syllables + Utf8Of(Syllable);
    Jamo := Jamo + Decomposed(Syllable);
  end;
  Secret := 'z' + Syllables + 'z';
  Masked('forty syllables', 'z' + Jamo + 'z');
  Secret := 'z' + Jamo + 'z';
  Masked('forty syllables, the other way round', 'z' + Syllables + 'z');
  Kept('forty syllables, one short', 'z' + Copy(Jamo, 1, Length(Jamo) - 3) + 'z');
end;

procedure TTestOffline.TestAKeyOfOnlyCombiningMarksIsRefusedAndStillMasked;
const
  REFUSED = 'api_key has surrounding whitespace or control characters';
  ACUTE = #$CC#$81;
  DOT = #$CC#$87;
var
  Keys: array[0..2] of String;
  I: Integer;
  Message: String;
begin
  Keys[0] := ACUTE;
  Keys[1] := ACUTE + DOT;
  Keys[2] := DOT + DOT + DOT + ACUTE;
  try
    for I := Low(Keys) to High(Keys) do
    begin
      ZBInitialize('keep-this-key-4');
      Message := '(no exception)';
      try
        ZBInitialize(Keys[I]);
      except
        on E: ZbException do
          Message := E.Message;
      end;
      { The fold keeps marks, so such a key has text to compare and is no
        longer refused. }
      AssertEquals('key ' + IntToStr(I), REFUSED, Message);
      AssertEquals('the key already set stays', 'keep-this-key-4', ZbApiKey);
      Message := '(no exception)';
      try
        ZbCheckedApiKey(Keys[I]);
      except
        on E: ZbException do
          Message := E.Message;
      end;
      AssertEquals('checked key ' + IntToStr(I), REFUSED, Message);
    end;
    { A letter with a mark is a key. }
    ZBInitialize('a' + ACUTE);
    AssertEquals('a letter and a mark', 'a' + ACUTE, ZbApiKey);
  finally
    UseDefaultUrls;
  end;
  { ZbMaskSecret still masks that exact sequence of characters. }
  AssertEquals('as it is', 'echo [REDACTED] end', ZbMaskSecret('echo [' + ACUTE + '] end', ACUTE));
  AssertEquals('two marks', 'x REDACTED y', ZbMaskSecret('x ' + ACUTE + DOT + ' y', ACUTE + DOT));
  AssertEquals('percent-encoded', 'x REDACTED y', ZbMaskSecret('x %CC%81 y', ACUTE));
  AssertEquals('percent-encoded, lower case', 'x REDACTED y', ZbMaskSecret('x %cc%81 y', ACUTE));
  AssertEquals('percent-encoded twice', ZB_SECRET_OMITTED_MESSAGE, ZbMaskSecret('x %25CC%2581 y', ACUTE));
  AssertEquals('JSON-escaped', ZB_SECRET_OMITTED_MESSAGE, ZbMaskSecret('x \u0301 y', ACUTE));
  AssertEquals('nothing to find', 'abc', ZbMaskSecret('abc', ACUTE));
end;

procedure TTestOffline.TestAnHtmlTitleHoldingALatin1NameIsRedacted;
const
  KEY = 'k' + #$C3#$A9 + 'y-title-2';
var
  Message: String;
begin
  try
    UseDefaultUrls;
    ZBInitialize(KEY);
    ZBMockResponse(200,
      '<html><head><title>Bad key k&eacute;y-title-2 here</title></head><body>x</body></html>',
      'text/html');
    Message := MockedGetMessage;
    AssertTrue(Message, Pos(ZB_SECRET_OMITTED_MESSAGE, Message) > 0);
    AssertEquals(Message, 0, Pos('title-2', Message));
    ZBMockResponse(200,
      '<html><head><title>Bad key K&Eacute;Y-TITLE-2 here</title></head><body>x</body></html>',
      'text/html');
    Message := MockedGetMessage;
    AssertTrue(Message, Pos(ZB_SECRET_OMITTED_MESSAGE, Message) > 0);
    { Control: another name is quoted, %u0027 is not decoded. }
    ZBMockResponse(200,
      '<html><head><title>Bad k&bogus;y here</title></head><body>x</body></html>', 'text/html');
    Message := MockedGetMessage;
    AssertEquals('Http Error: ZeroBounce returned an HTML error page ("Bad k&bogus;y here") instead of an API response.',
      Message);
    ZBInitialize('ab''cd-title-3');
    ZBMockResponse(200,
      '<html><head><title>Bad ab%u0027cd-title-3 here</title></head><body>x</body></html>', 'text/html');
    Message := MockedGetMessage;
    AssertEquals('Http Error: ZeroBounce returned an HTML error page ("Bad ab%u0027cd-title-3 here") instead of an API response.',
      Message);
  finally
    UseDefaultUrls;
  end;
end;

procedure TTestOffline.TestEveryRequestFunctionRecordsItsMethod;
const
  BAD_URL = 'http://example.com/refused';
  EXPECTED: array[0..5] of String = ('GET', 'POST', 'POST', 'PUT', 'POST', 'DELETE');
var
  Url: String;
  Form: TStringList;

  procedure Send(Call: Integer; const Where: String);
  begin
    case Call of
      0: ZBGetRequest(Where);
      1: ZBPostRequest(Where, '{"a":1}');
      2: ZBFormPostRequest(Where, 'a=b');
      3: ZBSendRequestWithHeader('PUT', Where, 'body', 'text/plain', 'X-Test', 'value');
      4: ZBPostRequest(Where, Form, 'a,b');
      5: ZBSendForeignKeyRequest('DELETE', Where, '', '', 'API-Key', 'value');
    end;
  end;

  { What the request did is not the point: the stub's answer may well be an
    error. }
  procedure Swallow(Call: Integer; const Where: String);
  begin
    try
      Send(Call, Where);
    except
      on E: Exception do
        ;
    end;
  end;

var
  Call: Integer;
begin
  Form := TStringList.Create;
  try
    Form.Add('a=b');
    EnsureStub;
    try
      for Call := Low(EXPECTED) to High(EXPECTED) do
      begin
        { A mock. }
        UseDefaultUrls;
        ZBMockResponse(200, '{"Credits":"1"}');
        Send(Call, ZbApiBaseURL + '/getcredits');
        AssertEquals('mock, call ' + IntToStr(Call), EXPECTED[Call], ZbLastRequestMethod);
        { A refused URL leaves the method of the request before it behind
          for no one. }
        try
          Send(Call, BAD_URL);
        except
          on E: ZbException do
            ;
        end;
        AssertEquals('refused, call ' + IntToStr(Call), '', ZbLastRequestMethod);
        { No mock: the method of the request that went out. }
        UseStub('method-' + IntToStr(Call));
        Url := ZbApiBaseURL + '/getcredits';
        Swallow(Call, Url);
        AssertEquals('stub, call ' + IntToStr(Call), EXPECTED[Call], ZbLastRequestMethod);
        { And a request with no key set is refused before it names a method. }
      end;
    finally
      ClearRecorded;
      UseDefaultUrls;
    end;
  finally
    Form.Free;
  end;
end;

type
  { Reads what this thread sees of the last request, then writes its own. }
  TLastRequestProbe = class(TThread)
  public
    SeenBody, SeenHeader: String;
    procedure Execute; override;
  end;

procedure TLastRequestProbe.Execute;
begin
  SeenBody := ZbLastRequestBody;
  SeenHeader := ZbLastRequestHeader;
  ZbLastRequestBody := 'thread-body';
  ZbLastRequestHeader := 'X-Thread: 1';
end;

procedure TTestOffline.TestTheLastBodyAndHeaderBelongToTheThread;
var
  Probe: TLastRequestProbe;
begin
  try
    UseDefaultUrls;
    ZBMockResponse(200, '{"Credits":"1"}');
    ZBSendRequestWithHeader('PUT', 'https://api.zerobounce.net/v2/x', 'main-body', 'text/plain',
      'X-Main', '1');
    { This thread sees what its own request sent. }
    AssertEquals('body', 'main-body', ZbLastRequestBody);
    AssertEquals('header', 'X-Main: 1', ZbLastRequestHeader);
    Probe := TLastRequestProbe.Create(True);
    try
      Probe.FreeOnTerminate := False;
      Probe.Start;
      Probe.WaitFor;
      { Another thread sees nothing of it, and what it writes stays there. }
      AssertEquals('the other thread sees no body', '', Probe.SeenBody);
      AssertEquals('the other thread sees no header', '', Probe.SeenHeader);
    finally
      Probe.Free;
    end;
    AssertEquals('body after the other thread', 'main-body', ZbLastRequestBody);
    AssertEquals('header after the other thread', 'X-Main: 1', ZbLastRequestHeader);
  finally
    UseDefaultUrls;
  end;
end;

procedure TTestOffline.TestALongMessageWithNoPayloadIsKept;
const
  { The text of the missing CA bundle error on Linux and macOS. }
  NO_CA_BUNDLE = 'No CA certificate bundle found to verify the TLS connection. ' +
    'Download a PEM bundle (for example https://curl.se/ca/cacert.pem) and either ' +
    'save it as cacert.pem beside the executable, assign its full path to ' +
    'ZbCACertFile (unit ZbUtility) before the first request, or set the ' +
    'SSL_CERT_FILE environment variable to that path.';
var
  Response: TZbRequestResponse;

  function MessageOf(const AMessage, Payload: String; Status: Integer): String;
  var
    Error: ZbException;
  begin
    Response := cDefaultMock;
    Response.StatusCode := Status;
    Response.Payload := Payload;
    Error := ZbException.FromResponse(AMessage, Response);
    try
      Result := Error.Message;
    finally
      Error.Free;
    end;
  end;

begin
  try
    UseDefaultUrls;
    AssertTrue('the text is longer than 299 characters', Length(NO_CA_BUNDLE) > 299);
    { No payload: the message stays, however long. }
    AssertEquals('no payload', NO_CA_BUNDLE, MessageOf(NO_CA_BUNDLE, '', 0));
    AssertEquals('a payload of white space', NO_CA_BUNDLE, MessageOf(NO_CA_BUNDLE, '  ' + #10, 0));
    AssertEquals('a very long message', StringOfChar('m', 5000), MessageOf(StringOfChar('m', 5000), '', 0));
    { A payload: 299 characters stay, 300 do not. }
    AssertEquals('299 with a payload', StringOfChar('m', 299), MessageOf(StringOfChar('m', 299), 'plain text body', 500));
    AssertEquals('300 with a payload', 'plain text body', MessageOf(StringOfChar('m', 300), 'plain text body', 500));
    AssertEquals('the long text with a payload', 'plain text body', MessageOf(NO_CA_BUNDLE, 'plain text body', 500));
    { A message that copies the payload is dropped at any length. }
    AssertEquals('a copy', 'plain text body', MessageOf('says: plain text body', 'plain text body', 500));
    { Access violation is dropped with or without a payload. }
    AssertEquals('access violation, no payload', 'Empty response from ZeroBounce (HTTP 0)',
      MessageOf('Access violation at address 0', '', 0));
    AssertEquals('access violation, payload', 'plain text body',
      MessageOf('Access violation at address 0', 'plain text body', 500));
    { The key is still masked in a long message. }
    ZBInitialize('long-message-key-6');
    AssertEquals('a long message with the key', StringOfChar('m', 400) + ' REDACTED',
      MessageOf(StringOfChar('m', 400) + ' long-message-key-6', '', 0));
  finally
    UseDefaultUrls;
  end;
end;

procedure TTestOffline.TestAJsonArrayIsNotAMessage;
const
  SENTENCE = 'ZeroBounce returned an error response.';

  function RaisedBy(Call: Integer): String;
  begin
    Result := '(no exception)';
    try
      case Call of
        0: ZbBulkValidationResultFetch('fid');
        1: ZbAiScoringResultFetch('fid');
        2: ZbEmailFinderResultFetch('fid');
        3: ZbWarmupDownloadSeeds('');
        4: ZbWarmupDownloadStatistics('sender@example.com', '');
      end;
    except
      on E: ZbException do
        Result := E.Message;
    end;
  end;

  function FromBody(const Payload: String): String;
  var
    Response: TZbRequestResponse;
    Error: ZbException;
  begin
    Response := cDefaultMock;
    Response.StatusCode := 200;
    Response.Payload := Payload;
    Error := ZbException.FromResponse('', Response);
    try
      Result := Error.Message;
    finally
      Error.Free;
    end;
  end;

var
  Call: Integer;
  Prefix: String;
begin
  AssertEquals('a list of numbers', SENTENCE, ZbMessageFromBody('[1,2,3]', 200));
  AssertEquals('a list of objects', SENTENCE, ZbMessageFromBody('[{"message":"nested"}]', 200));
  { On an error status a list is the API's own text, as it is. }
  AssertEquals('a list on an error status', '[{"message":"nested"}]', ZbMessageFromBody('[{"message":"nested"}]', 500));
  AssertEquals('a list after padding', SENTENCE, ZbMessageFromBody(' ' + #10 + '[{"a":1}]', 200));
  AssertEquals('an empty list', SENTENCE, ZbMessageFromBody('[]', 200));
  AssertEquals('from a response', SENTENCE, FromBody('[{"a":1}]'));
  { An object is as it was: its message, or else its text. }
  AssertEquals('an object with a message', 'File cannot be found.',
    ZbMessageFromBody('{"message":"File cannot be found."}', 404));
  AssertEquals('an object with a message, from a response', 'File cannot be found.',
    FromBody('{"success":false,"message":"File cannot be found."}'));
  AssertEquals('an object with an error', 'Invalid API key', ZbMessageFromBody('{"error":"Invalid API key"}', 500));
  AssertEquals('an object with no message', '{"a":1}', ZbMessageFromBody('{"a":1}', 500));
  { The downloads, with a list where the file should be. }
  try
    for Call := 0 to 4 do
    begin
      UseDefaultUrls;
      { Bulk, finder and Warmup downloads all mark the error as an HTTP one. }
      Prefix := 'Http Error: ';
      ZBMockResponse(200, '[{"a":1}]', 'application/json');
      AssertEquals('download ' + IntToStr(Call), Prefix + SENTENCE, RaisedBy(Call));
      ZBMockResponse(200, '[{"a":1}]', 'text/plain');
      AssertEquals('download ' + IntToStr(Call) + ', as plain text', Prefix + SENTENCE, RaisedBy(Call));
      ZBMockResponse(200, '{"message":"File cannot be found."}', 'application/json');
      AssertEquals('download ' + IntToStr(Call) + ', an object', Prefix + 'File cannot be found.', RaisedBy(Call));
    end;
  finally
    UseDefaultUrls;
  end;
end;


initialization
  Randomize;
  SweepNames := TStringList.Create;
  SweepOverloads := TStringList.Create;
  RegisterTest(TTestOffline);

finalization
  RawJsonNames.Free;
  if Stub <> nil then
  begin
    Stub.Terminate;
    WakeStubAccept(Stub.Port);
    Stub.WaitFor;
    Stub.Free;
  end;
  Gate.Free;
  SweepNames.Free;
  SweepOverloads.Free;

end.
