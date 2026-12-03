unit ZbStructures;

{$I zboptions.inc}{$H+}

interface

uses
    Classes, SysUtils, StrUtils, DateUtils, Types,
    {$IFDEF FPC}
    fpjson, jsonparser,
    {$ELSE}
    System.JSON,
    {$ENDIF}
    ZbUtility;

type
    TZbJSONValue = {$IFDEF FPC}TJSONData{$ELSE}TJSONValue{$ENDIF};
    TZbJson = class
    protected
        FCreated: Boolean;
        FJSONObject: TJSONObject;
    public
        class function Parse(JsonContent: String): TJSONObject;

        constructor Create(JsonContent: String);
        constructor CreateWrap(JObject: TJSONObject);
        destructor Destroy; override;
        function GetValue(Key: String): TZbJSONValue;
        function GetString(Key: String): String;
        function GetInteger(Key: String): Integer;
        function GetBoolean(Key: String): Boolean;
        function GetArray(Key: String; OUT JArray: TJSONArray): Boolean;
        { The trimmed value when it is a JSON string, or ''. }
        function GetText(Key: String): String;
        { The string field Key, which the result cannot do without: present,
          not null, and a JSON string. Raises otherwise. }
        function GetRequiredString(Key: String): String;
        { The decimal text of a required integer field sent as a JSON
          integer or as a JSON string (whose text is returned as it is);
          raises for a missing, null or other JSON value. }
        function GetIntegerText(Key: String): String;
        { Whether the key is present with a JSON null. }
        function IsNullValue(Key: String): Boolean;
        { The array field Key, or nil when it is missing or null: an optional
          list reads as empty. Raises for any other JSON type. }
        function GetOptionalArray(Key: String): TJSONArray;
        { The object field Key, or nil when it is missing or null. Raises for
          any other JSON type. }
        function GetOptionalObject(Key: String): TJSONObject;
        { A message field: a JSON string as it is, a list of strings joined
          with a line feed, or '' for a missing or null field. }
        function GetMessageText(Key: String): String;
        function KeyCount: Integer;
        function KeyAt(Index: Integer): String;
    end;

    TApiUsage = Record
        Total: Integer;
        StatusValid: Integer;
        StatusInvalid: Integer;
        StatusCatchAll: Integer;
        StatusDoNotMail: Integer;
        StatusSpamtrap: Integer;
        StatusUnknown: Integer;
        SubStatusToxic: Integer;
        SubStatusDisposable: Integer;
        SubStatusRoleBased: Integer;
        SubStatusPossibleTrap: Integer;
        SubStatusGlobalSuppression: Integer;
        SubStatusTimeoutExceeded: Integer;
        SubStatusMailServerTemporaryError: Integer;
        SubStatusMailServerDidNotRespond: Integer;
        SubStatusGreylisted: Integer;
        SubStatusAntispamSystem: Integer;
        SubStatusDoesNotAcceptMail: Integer;
        SubStatusExceptionOccurred: Integer;
        SubStatusFailedSyntaxCheck: Integer;
        SubStatusMailboxNotFound: Integer;
        SubStatusUnroutableIpAddress: Integer;
        SubStatusPossibleTypo: Integer;
        SubStatusNoDnsEntries: Integer;
        SubStatusRoleBasedCatchAll: Integer;
        SubStatusMailboxQuotaExceeded: Integer;
        SubStatusForcibleDisconnect: Integer;
        SubStatusFailedSmtpConnection: Integer;
        SubStatusAcceptAll: Integer;
        SubStatusMxForward: Integer;
        SubStatusAlternate: Integer;
        SubStatusBlocked: Integer;
        SubStatusAllowed: Integer;
        SubStatusGold: Integer;
        SubStatusRoleBasedAcceptAll: Integer;
        SubStatusLeadingPeriodRemoved: Integer;
        SubStatusAliasAddress: Integer;
        StartDate: TDate;
        EndDate: TDate;
    end;

    TZbScoreEmailResult = record
        Email: String;
        Score: Integer;
        HasScore: Boolean;
    end;

    TZbDetectedService = record
        Name: String;
        Key: String;
        Category: String;
    end;
    TZbDetectedServiceArray = array of TZbDetectedService;

    { Returned with domain_info and await_domain_info. }
    TZbDomainDetectedServices = record
        Integrations: TZbDetectedServiceArray;
        Services: TZbDetectedServiceArray;
    end;

    TZbValidationResult = record
        Address: String;
        Status: String;
        SubStatus: String;
        FreeEmail: boolean;
        DidYouMean: String;
        Account: String;
        Domain: String;
        DomainAgeDays: String;
        ActiveInDays: String;
        ActiveFirstSeen: String;
        SmtpProvider: String;
        CatchallDomain: boolean;
        MxRecord: String;
        MxFound: String;
        Firstname: String;
        Lastname: String;
        Gender: String;
        Country: String;
        Region: String;
        City: String;
        Zipcode: String;
        ProcessedAt: TDateTime;
        { Returned with domain_info. }
        DomainWebsiteExists: String;
        DomainRegistrantCompanyName: String;
        { The API's "Message" key, returned instead of a result while a
          greylist retry is still running. }
        Message: String;
        { False when domain_detected_services is absent or null. }
        HasDomainDetectedServices: Boolean;
        DomainDetectedServices: TZbDomainDetectedServices;
    end;

    TZbBatchError = record
        Error: String;
        EmailAddress: String;
    end;

    TZbBatchValidation = record
        EmailBatchLength: Integer;
        EmailBatch: array of TZbValidationResult;
        ErrorsLength: Integer;
        Errors: array of TZbBatchError;
    end;

    TZbFileFeedback = record
        Success: Boolean;
        Message: String;
        FileName: String;
        FileId: String;
    end;

    TZbFileStatus = record
        Success: Boolean;
        FileId: String;
        FileName: String;
        FileStatus: String;
        FilePhase2Status: String;
        ErrorReason: String;
        ReturnUrl: String;
        UploadDate: TDateTime;
        CompletePercentage: Double;
    end;

    TZbBulkResponse = record
        HasContent: Boolean;
        Feedback: TZbFileFeedback;
        Content: String;
    end;

    TZbDomainFormats = record
        Format: String;
        Confidence: String;
    end;

    TZbFindEmailResponse = record
        Email: String;
        EmailConfidence: String;
        Domain: String;
        CompanyName: String;
        DidYouMean: String;
        FailureReason: String;
    end;

    TZbDomainSearchResponse = record
        Domain: String;
        CompanyName: String;
        Format: String;
        Confidence: String;
        DidYouMean: String;
        FailureReason: String;
        OtherDomainFormats: array of TZbDomainFormats;
    end;

function ZbApiUsageFromJson(JsonContent: string): TApiUsage;
function ZbValidationFromJson(JsonObj: TZbJson): TZbValidationResult; {$IFNDEF FPC} overload; {$ENDIF}
function ZbValidationFromJson(JsonContent: string): TZbValidationResult; {$IFNDEF FPC} overload; {$ENDIF}
function ZbBatchErrorFromJson(JsonObj: TZbJson): TZbBatchError; {$IFNDEF FPC} overload; {$ENDIF}
function ZbBatchErrorFromJson(JsonContent: string): TZbBatchError; {$IFNDEF FPC} overload; {$ENDIF}
function ZbBatchValidationFromJson(JsonContent: string): TZBBatchValidation;
function ZbFileFeedbackFromJson(JsonContent: string): TZbFileFeedback;
function ZbFileStatusFromJson(JsonContent: string): TZbFileStatus;
{ True when getfile body is a JSON error/status object (incl. HTTP 200), aligned with other ZB SDKs. }
function ZbGetFileJsonIndicatesError(const JsonContent: string): Boolean;
(* The API's own message when a JSON body is an error with no "success" field
  to gate on: a non-empty "error", "error_message" or "Error" string, or ''.
  LIVE: an invalid or drained key answers validate, activity and getapiusage
  with {"error": ...}, and the filters with {"Error": ...}, on an HTTP 200. *)
function ZbErrorOnlyMessage(const Body: String): String;
(* Whether a JSON body is nothing but a message: an object with no "success"
  field that is empty, or has a message key (of any value) and no other key
  that is not null. {"domain":null} with no message is not. *)
function ZbMessageOnlyBody(const Body: String): Boolean;
(* For a call whose result is never a bare message - the email finder and
  domain search - raises on a message-only body. LIVE: guessformat answers an
  invalid or drained key with an HTTP 200 and {"Message": "..."}. Not for
  validate, which answers a repeated greylist_processing request with
  {"Message": "Greylist validation still in progress..."}, a result. *)
procedure ZbRaiseIfMessageOnly(const Response: TZbRequestResponse);
(* For a call that answers with an object of fields (the bulk file calls,
  validatebatch, activity, scoring and getapiusage): raises a ZbException
  with the response's status when an HTTP 200 body has nothing but a message
  (message, Message, error, error_message, Error or detail, of any value), is
  an empty object, or has every field that is not a message null, with or
  without a message ({"Credits":null} included). ZbGetCredits uses it too. The text
  is the message when it is a string, else
  'ZeroBounce returned an unexpected JSON response.'. A body that is not a
  JSON object is left to the parser of the call. Not for validate, which
  answers a greylist retry with {"Message": "..."}, a result; nor for the
  calls the API documents with no such answer. *)
procedure ZbRaiseIfNoResult(const Response: TZbRequestResponse);
(* As ZbRaiseIfNoResult, for a file status: the body also has to carry one
  field the status has (success, error_reason, file_id, file_name,
  upload_date, file_status, complete_percentage, file_phase_2_status or
  return_url) that is not null. {"foo": 1} is not a status; {"file_status":
  "Processing"} is. *)
procedure ZbRaiseIfNoFileStatus(const Response: TZbRequestResponse);
{ For a call that hands its raw JSON body to the caller: raises a ZbException
  with the response's status unless the body is one strict JSON value
  (ZbIsStrictJson). A proxy's text, a CSV labelled
  application/json or an empty body on a 2xx is not the API's answer. }
procedure ZbRequireJsonBody(const Response: TZbRequestResponse);
{ Whether Text is exactly one strict RFC 8259 JSON value, with only space,
  tab, CR and LF around it. fpjson's GetJSON is lenient (single quotes,
  unquoted keys, TRUE, leading zeros, raw control characters in strings), so
  every JSON body is checked with this first. }
function ZbIsStrictJson(const Text: String): Boolean;
function TZbDomainFormatsFromJson(JsonObj: TZbJson): TZbDomainFormats;
function TZbFindEmailResponseFromJson(JsonContent: string): TZbFindEmailResponse;
function TZbDomainSearchResponseFromJson(JsonContent: string): TZbDomainSearchResponse;
function TZbScoreEmailResultFromJson(JsonContent: string): TZbScoreEmailResult;
procedure Register;

implementation

    procedure Register;
    begin
    end;


    function TZbJson.GetText(Key: String): String;
    var
        JValue: TZbJSONValue;
    begin
        Result := '';
        JValue := GetValue(Key);
        if JValue = nil then
            Exit;
        {$IFDEF FPC}
        if JValue.JSONType <> jtString then
            Exit;
        Result := Trim(JValue.AsString);
        {$ELSE}
        if not (JValue is TJSONString) then
            Exit;
        Result := Trim(TJSONString(JValue).Value);
        {$ENDIF}
    end;

    function TZbJson.KeyCount: Integer;
    begin
        Result := FJSONObject.Count;
    end;

    function TZbJson.KeyAt(Index: Integer): String;
    begin
        {$IFDEF FPC}
        Result := FJSONObject.Names[Index];
        {$ELSE}
        Result := FJSONObject.Pairs[Index].JsonString.Value;
        {$ENDIF}
    end;

    { Whether a JSON key is the body's own "success" (the case does not matter,
      as in ZbSuccessFlagOfBody). }
    function ZbIsSuccessKey(const Key: String): Boolean;
    begin
        Result := LowerCase(Key) = 'success';
    end;

    { The parsed object, or nil when the body is not a JSON object or carries
      a real "success" flag (which ZbSuccessMeansFailure already judges). A
      "success" that is no flag (null, 2, "maybe", 0.4, an object) is read as
      if it were absent: the callers skip that key. }
    function ZbObjectWithoutSuccess(const Body: String): TZbJson;
    var
        Trimmed: String;
    begin
        Result := nil;
        Trimmed := Trim(Body);
        if (Trimmed = '') or (Trimmed[1] <> '{') then
            Exit;
        try
            Result := TZbJson.Create(Trimmed);
        except
            Result := nil;
            Exit;
        end;
        if (Result.FJSONObject = nil) or (ZbSuccessFlagOfBody(Trimmed) in [zsfTrue, zsfFalse]) then
            FreeAndNil(Result);
    end;

    function ZbErrorOnlyMessage(const Body: String): String;
    const
        ERROR_KEYS: array[0..2] of String = ('error', 'error_message', 'Error');
    var
        J: TZbJson;
        I: Integer;
    begin
        Result := '';
        J := ZbObjectWithoutSuccess(Body);
        if J = nil then
            Exit;
        try
            for I := Low(ERROR_KEYS) to High(ERROR_KEYS) do
            begin
                Result := J.GetText(ERROR_KEYS[I]);
                if Result <> '' then
                    Exit;
            end;
        finally
            J.Free;
        end;
    end;

    function ZbMessageOnlyBody(const Body: String): Boolean;
    const
        MESSAGE_KEYS: array[0..5] of String = ('error', 'message', 'error_message', 'Message', 'Error', 'detail');
    var
        J: TZbJson;
        I, K: Integer;
        Known, HasMessage: Boolean;
    begin
        Result := False;
        J := ZbObjectWithoutSuccess(Body);
        if J = nil then
            Exit;
        try
            { Message-only is defined by the keys alone: a message of any
              value (text, blank, null or a list) is an error (standard E3).
              Any other key has to be null, and the object has to be empty or
              carry a message: a null domain alone is a result. }
            HasMessage := False;
            for I := 0 to J.KeyCount - 1 do
            begin
                Known := False;
                for K := Low(MESSAGE_KEYS) to High(MESSAGE_KEYS) do
                    if J.KeyAt(I) = MESSAGE_KEYS[K] then
                        Known := True;
                if Known then
                    HasMessage := True
                else if ZbIsSuccessKey(J.KeyAt(I)) then
                    { Not a flag (a real one returned nil above): absent. }
                else if not J.IsNullValue(J.KeyAt(I)) then
                    Exit;
            end;
            Result := (J.KeyCount = 0) or HasMessage;
        finally
            J.Free;
        end;
    end;

    function ZbIsStrictJson(const Text: String): Boolean;
    var
        P, Len: Integer;

        procedure SkipWs;
        begin
            while (P <= Len) and ((Text[P] = ' ') or (Text[P] = #9) or (Text[P] = #10) or (Text[P] = #13)) do
                Inc(P);
        end;

        function IsDigit: Boolean;
        begin
            Result := (P <= Len) and (Text[P] >= '0') and (Text[P] <= '9');
        end;

        function Digits: Boolean;
        begin
            Result := IsDigit;
            while IsDigit do
                Inc(P);
        end;

        function Number: Boolean;
        begin
            Result := False;
            if (P <= Len) and (Text[P] = '-') then
                Inc(P);
            if (P <= Len) and (Text[P] = '0') then
                Inc(P)
            else if not Digits then
                Exit;
            if (P <= Len) and (Text[P] = '.') then
            begin
                Inc(P);
                if not Digits then
                    Exit;
            end;
            if (P <= Len) and ((Text[P] = 'e') or (Text[P] = 'E')) then
            begin
                Inc(P);
                if (P <= Len) and ((Text[P] = '+') or (Text[P] = '-')) then
                    Inc(P);
                if not Digits then
                    Exit;
            end;
            Result := True;
        end;

        function IsHex(C: Char): Boolean;
        begin
            Result := ((C >= '0') and (C <= '9')) or ((C >= 'a') and (C <= 'f')) or ((C >= 'A') and (C <= 'F'));
        end;

        function Str: Boolean;
        var
            K: Integer;
        begin
            Result := False;
            if (P > Len) or (Text[P] <> '"') then
                Exit;
            Inc(P);
            while P <= Len do
            begin
                if Text[P] = '"' then
                begin
                    Inc(P);
                    Result := True;
                    Exit;
                end;
                if Ord(Text[P]) < 32 then
                    Exit;
                if Text[P] = '\' then
                begin
                    Inc(P);
                    if P > Len then
                        Exit;
                    if Text[P] = 'u' then
                    begin
                        for K := 1 to 4 do
                        begin
                            Inc(P);
                            if (P > Len) or not IsHex(Text[P]) then
                                Exit;
                        end;
                    end
                    else if Pos(Text[P], '"\/bfnrt') = 0 then
                        Exit;
                end;
                Inc(P);
            end;
        end;

        function Literal(const Word: String): Boolean;
        begin
            Result := Copy(Text, P, Length(Word)) = Word;
            if Result then
                Inc(P, Length(Word));
        end;

        function Value(Depth: Integer): Boolean;
        begin
            Result := False;
            if (P > Len) or (Depth > 512) then
                Exit;
            if Text[P] = '{' then
            begin
                Inc(P);
                SkipWs;
                if (P <= Len) and (Text[P] = '}') then
                begin
                    Inc(P);
                    Result := True;
                    Exit;
                end;
                while True do
                begin
                    if not Str then
                        Exit;
                    SkipWs;
                    if (P > Len) or (Text[P] <> ':') then
                        Exit;
                    Inc(P);
                    SkipWs;
                    if not Value(Depth + 1) then
                        Exit;
                    SkipWs;
                    if (P <= Len) and (Text[P] = ',') then
                    begin
                        Inc(P);
                        SkipWs;
                        Continue;
                    end;
                    Result := (P <= Len) and (Text[P] = '}');
                    if Result then
                        Inc(P);
                    Exit;
                end;
            end
            else if Text[P] = '[' then
            begin
                Inc(P);
                SkipWs;
                if (P <= Len) and (Text[P] = ']') then
                begin
                    Inc(P);
                    Result := True;
                    Exit;
                end;
                while True do
                begin
                    SkipWs;
                    if not Value(Depth + 1) then
                        Exit;
                    SkipWs;
                    if (P <= Len) and (Text[P] = ',') then
                    begin
                        Inc(P);
                        Continue;
                    end;
                    Result := (P <= Len) and (Text[P] = ']');
                    if Result then
                        Inc(P);
                    Exit;
                end;
            end
            else if Text[P] = '"' then
                Result := Str
            else if Text[P] = 't' then
                Result := Literal('true')
            else if Text[P] = 'f' then
                Result := Literal('false')
            else if Text[P] = 'n' then
                Result := Literal('null')
            else
                Result := Number;
        end;

    begin
        P := 1;
        Len := Length(Text);
        SkipWs;
        Result := Value(0);
        if Result then
        begin
            SkipWs;
            Result := P > Len;
        end;
    end;

    (* Raises unless Text is one strict JSON value (ZbIsStrictJson): GetJSON
      stops after the first value and ignores the rest, so {"a":1} followed by
      a proxy's text would pass as JSON, and it takes almost-JSON besides. *)
    procedure ZbRequireNothingAfterJson(const Text: String);
    begin
        if ZbIsStrictJson(Text) then
            Exit;
        { No message for a blank body, so ZbException.FromResponse says it was
          empty, with its status. }
        if Trim(Text) = '' then
            raise Exception.Create('');
        raise Exception.Create('ZeroBounce returned a response that is not valid JSON.');
    end;

    procedure ZbRequireJsonBody(const Response: TZbRequestResponse);
    var
        Text: String;
        Data: TZbJSONValue;
        Valid: Boolean;
        Error: ZbException;
    begin
        { The body as it came: only space, tab, CR and LF may surround the
          value, which Trim would not tell from other control characters. }
        Text := Response.Payload;
        Valid := False;
        if ZbIsStrictJson(Text) then
        begin
            try
                {$IFDEF FPC}
                Data := GetJSON(Text);
                {$ELSE}
                Data := TJSONObject.ParseJSONValue(Text, True);
                {$ENDIF}
                Valid := Data <> nil;
                Data.Free;
            except
                Valid := False;
            end;
        end;
        if not Valid then
        begin
            Error := ZbException.FromResponse('', Response);
            Error.MarkJsonError;
            raise Error;
        end;
    end;

    procedure ZbRaiseIfMessageOnly(const Response: TZbRequestResponse);
    const
        MESSAGE_KEYS: array[0..5] of String = ('Message', 'message', 'error', 'error_message', 'Error', 'detail');
    var
        J: TZbJson;
        Text: String;
        I: Integer;
        Error: ZbException;
    begin
        if not ZbMessageOnlyBody(Response.Payload) then
            Exit;
        Text := '';
        J := TZbJson.Create(Trim(Response.Payload));
        try
            for I := Low(MESSAGE_KEYS) to High(MESSAGE_KEYS) do
                if Text = '' then
                begin
                    try
                        Text := J.GetMessageText(MESSAGE_KEYS[I]);
                    except
                        on Exception do
                            Text := '';
                    end;
                end;
        finally
            J.Free;
        end;
        Text := Trim(Text);
        if Text = '' then
            Text := 'ZeroBounce returned an unexpected JSON response.';
        Error := ZbException.FromResponse(Text, Response);
        Error.MarkHttpError;
        raise Error;
    end;

    function ZbIsMessageKey(const Key: String): Boolean;
    const
        MESSAGE_KEYS: array[0..5] of String = ('Message', 'message', 'error', 'error_message', 'Error', 'detail');
    var
        I: Integer;
    begin
        Result := False;
        for I := Low(MESSAGE_KEYS) to High(MESSAGE_KEYS) do
            if Key = MESSAGE_KEYS[I] then
                Result := True;
    end;

    { The first message key holding a string (or a list of strings), or ''. }
    function ZbBodyMessage(J: TZbJson): String;
    const
        MESSAGE_KEYS: array[0..5] of String = ('Message', 'message', 'error', 'error_message', 'Error', 'detail');
    var
        I: Integer;
    begin
        Result := '';
        for I := Low(MESSAGE_KEYS) to High(MESSAGE_KEYS) do
            if Result = '' then
                try
                    Result := Trim(J.GetMessageText(MESSAGE_KEYS[I]));
                except
                    on Exception do
                        Result := '';
                end;
    end;

    { The parsed object, or nil when the body is not a JSON object (the typed
      parser of the call then says so). }
    function ZbParsedObject(const Body: String): TZbJson;
    begin
        Result := nil;
        try
            Result := TZbJson.Create(Body);
        except
            on Exception do
                Result := nil;
        end;
        if (Result <> nil) and (Result.FJSONObject = nil) then
            FreeAndNil(Result);
    end;

    procedure ZbRaiseNoResult(J: TZbJson; const Response: TZbRequestResponse);
    var
        Text: String;
        Error: ZbException;
    begin
        Text := ZbBodyMessage(J);
        if Text = '' then
            Text := 'ZeroBounce returned an unexpected JSON response.';
        Error := ZbException.FromResponse(Text, Response);
        Error.MarkHttpError;
        raise Error;
    end;

    procedure ZbRaiseIfNoResult(const Response: TZbRequestResponse);
    var
        J: TZbJson;
        I: Integer;
        Found: Boolean;
        Flag: TZbSuccessFlag;
    begin
        J := ZbParsedObject(Response.Payload);
        if J = nil then
            Exit;
        { A "success" that is no flag neither counts as a result nor hides
          that there is none. }
        Flag := ZbSuccessFlagOfBody(Response.Payload);
        try
            Found := False;
            for I := 0 to J.KeyCount - 1 do
                if not ZbIsMessageKey(J.KeyAt(I)) and not J.IsNullValue(J.KeyAt(I)) and
                   (not ZbIsSuccessKey(J.KeyAt(I)) or (Flag = zsfTrue)) then
                    Found := True;
            if not Found then
                ZbRaiseNoResult(J, Response);
        finally
            J.Free;
        end;
    end;

    procedure ZbRaiseIfNoFileStatus(const Response: TZbRequestResponse);
    const
        STATUS_KEYS: array[0..8] of String = ('success', 'error_reason', 'file_id', 'file_name',
            'upload_date', 'file_status', 'complete_percentage', 'file_phase_2_status', 'return_url');
    var
        J: TZbJson;
        I: Integer;
        Found: Boolean;
        Flag: TZbSuccessFlag;
    begin
        J := ZbParsedObject(Response.Payload);
        if J = nil then
            Exit;
        Flag := ZbSuccessFlagOfBody(Response.Payload);
        try
            Found := False;
            for I := Low(STATUS_KEYS) to High(STATUS_KEYS) do
                if not J.IsNullValue(STATUS_KEYS[I]) and
                   (not ZbIsSuccessKey(STATUS_KEYS[I]) or (Flag = zsfTrue)) then
                    Found := True;
            if not Found then
                ZbRaiseNoResult(J, Response);
        finally
            J.Free;
        end;
    end;

    { Field types are part of the response shape (standard E7): a field that
      arrives with a JSON type its model does not take is not the API's answer.
      The call turns this into a ZbException with the HTTP status. }
    { Whether Text is an optional '-' and decimal digits only, in Integer
      range (TryStrToInt would also take ' 5', '+5' and '$1F'). }
    function ZbDecimalInteger(const Text: String; out Value: Integer): Boolean;
    var
        I, Start: Integer;
        Wide: Int64;
    begin
        Result := False;
        Value := 0;
        Start := 1;
        if (Length(Text) > 0) and (Text[1] = '-') then
            Start := 2;
        if Length(Text) < Start then
            Exit;
        for I := Start to Length(Text) do
            if not (Text[I] in ['0'..'9']) then
                Exit;
        if not TryStrToInt64(Text, Wide) or (Wide < Low(Integer)) or (Wide > High(Integer)) then
            Exit;
        Value := Integer(Wide);
        Result := True;
    end;

    procedure ZbRaiseFieldType(const Key: String);
    begin
        raise Exception.CreateFmt(
            'ZeroBounce returned the field "%s" missing or with the wrong JSON type.', [Key]);
    end;

    constructor TZbJson.Create(JsonContent: String);
    begin
        inherited Create;
        FJSONObject := Parse(JsonContent);
        FCreated := True;
    end;

    constructor TZbJson.CreateWrap(JObject: TJSONObject);
    begin
        inherited Create;
        FJSONObject := JObject;
        FCreated := False;
    end;

    destructor TZbJson.Destroy;
    begin
        if FCreated and (FJSONObject <> nil) then
            FJSONObject.Free;
        inherited Destroy;
    end;

    class function TZbJson.Parse(JsonContent: String): TJSONObject;
    var
        Data: TZbJSONValue;
    begin
        ZbRequireNothingAfterJson(JsonContent);
        {$IFDEF FPC}
        Data := GetJSON(JsonContent);
        {$ELSE}
        Data := TJSONObject.ParseJSONValue(JsonContent, True);
        {$ENDIF}
        { Every typed result is read from a JSON object. Another JSON value (a
          string, a number, true, null, an array) is not the API's answer
          either: it raises, and the call reports it as an error with the
          HTTP status, rather than a result filled with defaults. }
        if Data is TJSONObject then
            Result := TJSONObject(Data)
        else
        begin
            Data.Free;
            raise Exception.Create('ZeroBounce returned JSON that is not an object.');
        end;
    end;

    function TZbJson.GetValue(Key: String): TZbJSONValue;
    {$IFNDEF FPC}
    var
        I: Integer;
    {$ENDIF}
    begin
        {$IFDEF FPC}
        Result := FJSONObject.Find(Key);
        {$ELSE}
        { The exact key. FindValue reads its argument as a JSON path, so a key
          a.b would be looked up as b inside a, and an empty one is the
          object itself. }
        Result := nil;
        for I := 0 to FJSONObject.Count - 1 do
            if FJSONObject.Pairs[I].JsonString.Value = Key then
            begin
                Result := FJSONObject.Pairs[I].JsonValue;
                Exit;
            end;
        {$ENDIF}
    end;

    function TZbJson.GetString(Key: String): String;
    var
        JValue: TZbJSONValue;
    begin
        Result := '';
        JValue := GetValue(Key);
        if JValue = nil then exit;

        {$IFDEF FPC}
        if JValue.IsNull then exit;
        if JValue.JSONType <> jtString then ZbRaiseFieldType(Key);
        Result := JValue.AsString;
        {$ELSE}
        if JValue.Null then exit;
        if not (JValue is TJSONString) then ZbRaiseFieldType(Key);
        Result := JValue.AsType<String>;
        {$ENDIF}
    end;

    { A missing key reads like a null one (standard B): an optional field
      the API leaves out is the empty value, never an error. }
    function TZbJson.IsNullValue(Key: String): Boolean;
    var
        JValue: TZbJSONValue;
    begin
        JValue := GetValue(Key);
        {$IFDEF FPC}
        Result := (JValue = nil) or JValue.IsNull;
        {$ELSE}
        Result := (JValue = nil) or JValue.Null;
        {$ENDIF}
    end;

    function TZbJson.GetOptionalArray(Key: String): TJSONArray;
    var
        JValue: TZbJSONValue;
    begin
        Result := nil;
        JValue := GetValue(Key);
        if JValue = nil then
            Exit;
        {$IFDEF FPC}
        if JValue.IsNull then
            Exit;
        if JValue.JSONType <> jtArray then
            ZbRaiseFieldType(Key);
        {$ELSE}
        if JValue.Null then
            Exit;
        if not (JValue is TJSONArray) then
            ZbRaiseFieldType(Key);
        {$ENDIF}
        Result := TJSONArray(JValue);
    end;

    function TZbJson.GetOptionalObject(Key: String): TJSONObject;
    var
        JValue: TZbJSONValue;
    begin
        Result := nil;
        JValue := GetValue(Key);
        if JValue = nil then
            Exit;
        {$IFDEF FPC}
        if JValue.IsNull then
            Exit;
        if JValue.JSONType <> jtObject then
            ZbRaiseFieldType(Key);
        {$ELSE}
        if JValue.Null then
            Exit;
        if not (JValue is TJSONObject) then
            ZbRaiseFieldType(Key);
        {$ENDIF}
        Result := TJSONObject(JValue);
    end;

    function TZbJson.GetMessageText(Key: String): String;
    var
        JValue: TZbJSONValue;
        I: Integer;
    begin
        Result := '';
        JValue := GetValue(Key);
        if JValue = nil then
            Exit;
        {$IFDEF FPC}
        if JValue.IsNull then
            Exit;
        if JValue.JSONType <> jtArray then
        begin
            Result := GetString(Key);
            Exit;
        end;
        for I := 0 to TJSONArray(JValue).Count - 1 do
        begin
            if TJSONArray(JValue).Items[I].JSONType <> jtString then
                ZbRaiseFieldType(Key);
            if I > 0 then
                Result := Result + #10;
            Result := Result + TJSONArray(JValue).Items[I].AsString;
        end;
        {$ELSE}
        if JValue.Null then
            Exit;
        if not (JValue is TJSONArray) then
        begin
            Result := GetString(Key);
            Exit;
        end;
        for I := 0 to TJSONArray(JValue).Count - 1 do
        begin
            if not (TJSONArray(JValue).Items[I] is TJSONString) then
                ZbRaiseFieldType(Key);
            if I > 0 then
                Result := Result + #10;
            Result := Result + TJSONString(TJSONArray(JValue).Items[I]).Value;
        end;
        {$ENDIF}
    end;

    function TZbJson.GetRequiredString(Key: String): String;
    var
        JValue: TZbJSONValue;
    begin
        JValue := GetValue(Key);
        {$IFDEF FPC}
        if (JValue = nil) or (JValue.JSONType <> jtString) then ZbRaiseFieldType(Key);
        {$ELSE}
        if (JValue = nil) or not (JValue is TJSONString) then ZbRaiseFieldType(Key);
        {$ENDIF}
        Result := GetString(Key);
    end;

    function TZbJson.GetIntegerText(Key: String): String;
    var
        JValue: TZbJSONValue;
    begin
        JValue := GetValue(Key);
        {$IFDEF FPC}
        if (JValue <> nil) and ((JValue is TJSONIntegerNumber) or (JValue is TJSONInt64Number)) then
            Exit(IntToStr(JValue.AsInt64));
        {$ELSE}
        if (JValue is TJSONNumber) and (Pos('.', JValue.Value) = 0) and
            (Pos('e', LowerCase(JValue.Value)) = 0) then
            Exit(JValue.Value);
        {$ENDIF}
        Result := GetRequiredString(Key);
    end;

    function TZbJson.GetInteger(Key: String): Integer;
    var
        JValue: TZbJSONValue;
        Wide: Int64;
    begin
        Result := 0;
        JValue := GetValue(Key);
        if JValue = nil then exit;

        {$IFDEF FPC}
        if JValue.IsNull then exit;
        { A JSON integer: fpjson would read true as 1, 5.5 as 6 and "5" as 5. }
        if not ((JValue is TJSONIntegerNumber) or (JValue is TJSONInt64Number)) then
            ZbRaiseFieldType(Key);
        { fpjson reads a TJSONInt64Number through AsInteger, which cuts
          4294967297 down to 1: a value outside Integer is not a count. }
        Wide := JValue.AsInt64;
        if (Wide < Low(Integer)) or (Wide > High(Integer)) then
            ZbRaiseFieldType(Key);
        Result := Integer(Wide);
        {$ELSE}
        if JValue.Null then exit;
        if not (JValue is TJSONNumber) or (Pos('.', JValue.Value) > 0) or
            (Pos('e', LowerCase(JValue.Value)) > 0) then
            ZbRaiseFieldType(Key);
        if not TryStrToInt64(JValue.Value, Wide) or (Wide < Low(Integer)) or
            (Wide > High(Integer)) then
            ZbRaiseFieldType(Key);
        Result := Integer(Wide);
        {$ENDIF}
    end;

    function TZbJson.GetBoolean(Key: String): Boolean;
    var
        JValue: TZbJSONValue;
    begin
        Result := False;
        JValue := GetValue(Key);
        if JValue = nil then exit;

        {$IFDEF FPC}
        if JValue.IsNull then exit;
        if JValue.JSONType <> jtBoolean then ZbRaiseFieldType(Key);
        Result := JValue.AsBoolean;
        {$ELSE}
        if JValue.Null then exit;
        if not (JValue is TJSONBool) then ZbRaiseFieldType(Key);
        Result := JValue.AsType<Boolean>;
        {$ENDIF}
    end;

    function TZbJson.GetArray(Key: String; OUT JArray: TJSONArray): Boolean;
    begin
        {$IFDEF FPC}
        Result := FJSONObject.Find(Key, JArray);
        {$ELSE}
        Result := FJSONObject.TryGetValue<TJSONArray>(Key, JArray);
        {$ENDIF}
    end;

    function ZbApiUsageFromJson(JsonContent: string): TApiUsage;
    var
        JsonObj: TZbJson;

        function ExtractDate(DateString: String): TDate;
        var
            Day, Month, Year: Integer;
            {$IFNDEF FPC}
            ASplit: TStringDynArray;
            {$ENDIF}
        begin
            {$IFDEF FPC}
            { Every part starts at 0 and the count is checked: a short string
              such as 11/17 is not a date, whatever the stack held. }
            Day := 0;
            Month := 0;
            Year := 0;
            if SScanf(DateString, '%d/%d/%d', [@Month, @Day, @Year]) <> 3 then
                raise EConvertError.CreateFmt('Invalid date/timestamp : "%s"', [DateString]);
            {$ELSE}
            ASplit := SplitString(DateString, '/');
            if Length(ASplit) < 3 then
                raise EConvertError.CreateFmt('Invalid date/timestamp : "%s"', [DateString]);
            Month := StrToInt(ASplit[0]);
            Day := StrToInt(ASplit[1]);
            Year := StrToInt(ASplit[2]);
            {$ENDIF}
            Result := EncodeDateTime(Year, Month, Day, 0, 0, 0, 0);
        end;

    begin
        JsonObj := TZbJson.Create(JsonContent);
        try
            Result.Total :=                               JsonObj.GetInteger('total');
            Result.StatusValid :=                         JsonObj.GetInteger('status_valid');
            Result.StatusInvalid :=                       JsonObj.GetInteger('status_invalid');
            Result.StatusCatchAll :=                      JsonObj.GetInteger('status_catch_all');
            Result.StatusDoNotMail :=                     JsonObj.GetInteger('status_do_not_mail');
            Result.StatusSpamtrap :=                      JsonObj.GetInteger('status_spamtrap');
            Result.StatusUnknown :=                       JsonObj.GetInteger('status_unknown');
            Result.SubStatusToxic :=                      JsonObj.GetInteger('sub_status_toxic');
            Result.SubStatusDisposable :=                 JsonObj.GetInteger('sub_status_disposable');
            Result.SubStatusRoleBased :=                  JsonObj.GetInteger('sub_status_role_based');
            Result.SubStatusPossibleTrap :=               JsonObj.GetInteger('sub_status_possible_trap');
            Result.SubStatusGlobalSuppression :=          JsonObj.GetInteger('sub_status_global_suppression');
            Result.SubStatusTimeoutExceeded :=            JsonObj.GetInteger('sub_status_timeout_exceeded');
            Result.SubStatusMailServerTemporaryError :=   JsonObj.GetInteger('sub_status_mail_server_temporary_error');
            Result.SubStatusMailServerDidNotRespond :=    JsonObj.GetInteger('sub_status_mail_server_did_not_respond');
            Result.SubStatusGreylisted :=                 JsonObj.GetInteger('sub_status_greylisted');
            Result.SubStatusAntispamSystem :=             JsonObj.GetInteger('sub_status_antispam_system');
            Result.SubStatusDoesNotAcceptMail :=          JsonObj.GetInteger('sub_status_does_not_accept_mail');
            Result.SubStatusExceptionOccurred :=          JsonObj.GetInteger('sub_status_exception_occurred');
            Result.SubStatusFailedSyntaxCheck :=          JsonObj.GetInteger('sub_status_failed_syntax_check');
            Result.SubStatusMailboxNotFound :=            JsonObj.GetInteger('sub_status_mailbox_not_found');
            Result.SubStatusUnroutableIpAddress :=        JsonObj.GetInteger('sub_status_unroutable_ip_address');
            Result.SubStatusPossibleTypo :=               JsonObj.GetInteger('sub_status_possible_typo');
            Result.SubStatusNoDnsEntries :=               JsonObj.GetInteger('sub_status_no_dns_entries');
            Result.SubStatusRoleBasedCatchAll :=          JsonObj.GetInteger('sub_status_role_based_catch_all');
            Result.SubStatusMailboxQuotaExceeded :=       JsonObj.GetInteger('sub_status_mailbox_quota_exceeded');
            Result.SubStatusForcibleDisconnect :=         JsonObj.GetInteger('sub_status_forcible_disconnect');
            Result.SubStatusFailedSmtpConnection :=       JsonObj.GetInteger('sub_status_failed_smtp_connection');
            Result.SubStatusAcceptAll :=                  JsonObj.GetInteger('sub_status_accept_all');
            Result.SubStatusMxForward :=                  JsonObj.GetInteger('sub_status_mx_forward');
            Result.SubStatusAlternate :=                  JsonObj.GetInteger('sub_status_alternate');
            Result.SubStatusBlocked :=                    JsonObj.GetInteger('sub_status_blocked');
            Result.SubStatusAllowed :=                    JsonObj.GetInteger('sub_status_allowed');
            Result.SubStatusGold :=                       JsonObj.GetInteger('sub_status_gold');
            Result.SubStatusRoleBasedAcceptAll :=         JsonObj.GetInteger('sub_status_role_based_accept_all');
            Result.SubStatusLeadingPeriodRemoved :=       JsonObj.GetInteger('sub_status_leading_period_removed');
            Result.SubStatusAliasAddress :=               JsonObj.GetInteger('sub_status_alias_address');

            { A null or missing date is no date (0), as a null upload_date is. }
            if JsonObj.IsNullValue('start_date') then
                Result.StartDate := 0
            else
                Result.StartDate := ExtractDate(JsonObj.GetString('start_date'));
            if JsonObj.IsNullValue('end_date') then
                Result.EndDate := 0
            else
                Result.EndDate := ExtractDate(JsonObj.GetString('end_date'));

        finally
            JsonObj.Free;
        end;
    end;

    function ZbValidationFromJson(JsonContent: string): TZbValidationResult;
    var
        JsonObj: TZbJson;
    begin
        JsonObj := TZbJson.Create(JsonContent);
        try
            Result := ZbValidationFromJson(JsonObj);
        finally
            JsonObj.Free;
        end;
    end;

    function ZbDetectedServiceListFromJson(Parent: TZbJson; const Key: String): TZbDetectedServiceArray;
    var
        JArray: TJSONArray;
        IIndex: Integer;
        AListItem: TJSONObject;
        Wrap: TZbJson;
    begin
        Result := nil;
        { A missing or null list is empty. }
        JArray := Parent.GetOptionalArray(Key);
        if (JArray = nil) or (JArray.Count = 0) then
            Exit;
        SetLength(Result, JArray.Count);
        for IIndex := 0 to JArray.Count - 1 do
        begin
            {$IFDEF FPC}
            if JArray.Items[IIndex].JSONType <> jtObject then
                ZbRaiseFieldType(Key);
            AListItem := JArray.Objects[IIndex];
            {$ELSE}
            if not (JArray[IIndex] is TJSONObject) then
                ZbRaiseFieldType(Key);
            AListItem := JArray[IIndex] as TJSONObject;
            {$ENDIF}
            Wrap := TZbJson.CreateWrap(AListItem);
            try
                Result[IIndex].Name := Wrap.GetString('name');
                Result[IIndex].Key := Wrap.GetString('key');
                Result[IIndex].Category := Wrap.GetString('category');
            finally
                Wrap.Free;
            end;
        end;
    end;

    function ZbValidationFromJson(JsonObj: TZbJSon): TZbValidationResult;
    var
        DetectedObj: TJSONObject;
        DetectedWrap: TZbJson;

        function ExtractDateTime(DateString: String): TDateTime;
        var
            Day, Month, Year, Hour, Minute, Second: Integer;
            { An Integer: SScanf's %d stores an Integer, which a Word would
              not hold. }
            Milis: Integer;
            Text, Fraction: String;
            Separator, DotPos, Digits, I: Integer;
            {$IFNDEF FPC}
            ASplitMain: TStringDynArray;
            ASplitAux: TStringDynArray;
            {$ENDIF}
        begin
            { Every part starts at 0, so a date with no fraction reads as .000
              and not as whatever the stack held. }
            Year := 0;
            Month := 0;
            Day := 0;
            Hour := 0;
            Minute := 0;
            Second := 0;
            Milis := 0;
            Text := DateString;
            { The date and the time are told apart by a space or a T. }
            Separator := Pos('T', Text);
            if Separator > 0 then
                Text[Separator] := ' ';
            { The fraction is a decimal of seconds, not a count of
              milliseconds: .5 is 500, .12 is 120 and .592 is 592. More than
              three digits is not a time. }
            DotPos := Pos('.', Text);
            if DotPos > 0 then
            begin
                Fraction := Copy(Text, DotPos + 1, MaxInt);
                Text := Copy(Text, 1, DotPos - 1);
                Digits := 0;
                while (Digits < Length(Fraction)) and (Fraction[Digits + 1] in ['0'..'9']) do
                    Inc(Digits);
                if (Digits < 1) or (Digits > 3) or (Digits <> Length(Fraction)) then
                    raise EConvertError.CreateFmt('Invalid date/timestamp : "%s"', [DateString]);
                Milis := StrToInt(Copy(Fraction, 1, Digits));
                for I := Digits to 2 do
                    Milis := Milis * 10;
            end;
            // %Y-%m-%d %H:%M:%S
            {$IFDEF FPC}
            SScanf(
                Text,
                '%d-%d-%d %d:%d:%d',
                [@Year, @Month, @Day, @Hour, @Minute, @Second]
            );
            {$ELSE}
            // no sscanf in Delphi
            ASplitMain := SplitString(Text, ' ');
            if Length(ASplitMain) < 2 then
                raise EConvertError.CreateFmt('Invalid date/timestamp : "%s"', [DateString]);

            // %Y-%m-%d
            ASplitAux := SplitString(ASplitMain[0], '-');
            if Length(ASplitAux) < 3 then
                raise EConvertError.CreateFmt('Invalid date/timestamp : "%s"', [DateString]);
            Year := StrToInt(ASplitAux[0]);
            Month := StrToInt(ASplitAux[1]);
            Day := StrToInt(ASplitAux[2]);

            // %H:%M:%S
            ASplitAux := SplitString(ASplitMain[1], ':');
            if Length(ASplitAux) < 3 then
                raise EConvertError.CreateFmt('Invalid date/timestamp : "%s"', [DateString]);
            Hour := StrToInt(ASplitAux[0]);
            Minute := StrToInt(ASplitAux[1]);
            Second := StrToInt(ASplitAux[2]);
            {$ENDIF}
            Result := EncodeDateTime(Year, Month, Day, Hour, Minute, Second, Milis);
        end;
    begin
        { A result names its address and status, as JSON strings. The one
          answer without them is a greylist_processing validate still in
          progress, which carries its text in Message. }
        if JsonObj.GetText('Message') = '' then
        begin
            JsonObj.GetRequiredString('address');
            JsonObj.GetRequiredString('status');
        end;
        Result.Address :=       JsonObj.GetString('address');
        Result.Status :=        JsonObj.GetString('status');
        Result.SubStatus :=     JsonObj.GetString('sub_status');
        Result.FreeEmail :=     JsonObj.GetBoolean('free_email');

        Result.DidYouMean :=    JsonObj.GetString('did_you_mean');
        Result.Account :=       JsonObj.GetString('account');
        Result.Domain :=        JsonObj.GetString('domain');
        Result.DomainAgeDays := JsonObj.GetString('domain_age_days');
        Result.ActiveInDays := JsonObj.GetString('active_in_days');
        Result.ActiveFirstSeen := JsonObj.GetString('active_first_seen');
        Result.SmtpProvider :=  JsonObj.GetString('smtp_provider');
        Result.CatchallDomain := JsonObj.GetBoolean('catchall_domain');
        Result.MxRecord :=      JsonObj.GetString('mx_record');
        Result.MxFound :=       JsonObj.GetString('mx_found');
        Result.Firstname :=     JsonObj.GetString('firstname');
        Result.Lastname :=      JsonObj.GetString('lastname');
        Result.Gender :=        JsonObj.GetString('gender');
        Result.Country :=       JsonObj.GetString('country');
        Result.Region :=        JsonObj.GetString('region');
        Result.City :=          JsonObj.GetString('city');
        Result.Zipcode :=       JsonObj.GetString('zipcode');

        { A greylist retry that is still running answers with "Message" and no
          processed_at, so an absent date leaves ProcessedAt at zero rather
          than raising. }
        if Trim(JsonObj.GetString('processed_at')) = '' then
            Result.ProcessedAt := 0
        else
            Result.ProcessedAt := ExtractDateTime(JsonObj.GetString('processed_at'));

        Result.DomainWebsiteExists := JsonObj.GetString('domain_website_exists');
        Result.DomainRegistrantCompanyName := JsonObj.GetString('domain_registrant_company_name');
        Result.HasDomainDetectedServices := False;
        Result.DomainDetectedServices.Integrations := nil;
        Result.DomainDetectedServices.Services := nil;
        DetectedObj := JsonObj.GetOptionalObject('domain_detected_services');
        if DetectedObj <> nil then
        begin
            DetectedWrap := TZbJson.CreateWrap(DetectedObj);
            try
                Result.HasDomainDetectedServices := True;
                Result.DomainDetectedServices.Integrations :=
                    ZbDetectedServiceListFromJson(DetectedWrap, 'integrations');
                Result.DomainDetectedServices.Services :=
                    ZbDetectedServiceListFromJson(DetectedWrap, 'services');
            finally
                DetectedWrap.Free;
            end;
        end;
        { Note the capital M: that is the key the API uses. }
        Result.Message := JsonObj.GetString('Message');
    end;


    function ZbBatchErrorFromJson(JsonContent: string): TZbBatchError;
    var
        JsonObj: TZbJson;
    begin
        JsonObj := TZbJson.Create(JsonContent);
        try
            Result := ZbBatchErrorFromJson(JsonObj);
        finally
            JsonObj.Free;
        end;
    end;

    function ZbBatchErrorFromJson(JsonObj: TZbJSon): TZbBatchError;
    begin
        Result.Error := JsonObj.GetString('error');
        Result.EmailAddress := JsonObj.GetString('email_address');
    end;

    function ZbBatchValidationFromJson(JsonContent: String): TZBBatchValidation;
    var
        JsonObj: TZbJSon;
        JArray: TJSONArray;
        IIndex: Integer;
        AListItem: TJSONObject;
        Wrap: TZbJson;
    begin
        JsonObj := TZbJson.Create(JsonContent);
        try
            // parse emails validations; a missing or null list is empty
            JArray := JsonObj.GetOptionalArray('email_batch');
            Result.EmailBatchLength := 0;
            if JArray <> nil then
                Result.EmailBatchLength := JArray.Count;
            if Result.EmailBatchLength > 0 then
            begin
                SetLength(Result.EmailBatch, Result.EmailBatchLength);
                for IIndex := 0 to Result.EmailBatchLength - 1 do
                begin
                    {$IFDEF FPC}
                    AListItem := JArray.Objects[IIndex];
                    {$ELSE}
                    AListItem := JArray[IIndex] as TJSONObject;
                    {$ENDIF}
                    Wrap := TZbJson.CreateWrap(AListItem);
                    try
                        Result.EmailBatch[IIndex] := ZbValidationFromJson(Wrap);
                    finally
                        Wrap.Free;
                    end;
                end;
            end;

            // parse errors; a missing or null list is empty
            JArray := JsonObj.GetOptionalArray('errors');
            Result.ErrorsLength := 0;
            if JArray <> nil then
                Result.ErrorsLength := JArray.Count;
            if Result.ErrorsLength > 0 then
            begin
                SetLength(Result.Errors, Result.ErrorsLength);
                for IIndex := 0 to Result.ErrorsLength - 1 do
                begin
                    {$IFDEF FPC}
                    AListItem := JArray.Objects[IIndex];
                    {$ELSE}
                    AListItem := JArray[IIndex] as TJSONObject;
                    {$ENDIF}
                    Wrap := TZbJson.CreateWrap(AListItem);
                    try
                        Result.Errors[IIndex] := ZbBatchErrorFromJson(Wrap);
                    finally
                        Wrap.Free;
                    end;
                end;
            end;
        finally
            JsonObj.Free;
        end;
    end;

    function ZbGetFileJsonIndicatesError(const JsonContent: string): Boolean;
    var
        J: TZbJson;
        V: TZbJSONValue;
        Trimmed: String;

        function HasText(const Key: String): Boolean;
        var
            Value: TZbJSONValue;
        begin
            Value := J.GetValue(Key);
            {$IFDEF FPC}
            if (Value = nil) or Value.IsNull then
                Result := False
            else if Value.JSONType = jtString then
                Result := Length(Trim(Value.AsString)) > 0
            else
                Result := True;
            {$ELSE}
            if (Value = nil) or Value.Null then
                Result := False
            else if Value is TJSONString then
                Result := Length(Trim(Value.Value)) > 0
            else
                Result := True;
            {$ENDIF}
        end;

    begin
        Result := False;
        Trimmed := Trim(JsonContent);
        if (Length(Trimmed) < 1) or (Trimmed[1] <> '{') then
            Exit;
        try
            J := TZbJson.Create(JsonContent);
        except
            Exit;
        end;
        try
            V := J.GetValue('success');
            if V <> nil then
            begin
                {$IFDEF FPC}
                case V.JSONType of
                    jtBoolean:
                        if not V.AsBoolean then
                        begin
                            Result := True;
                            Exit;
                        end;
                    jtString:
                        if SameText(Trim(V.AsString), 'False') or SameText(Trim(V.AsString), 'false') then
                        begin
                            Result := True;
                            Exit;
                        end;
                end;
                {$ELSE}
                if V is TJSONBool then
                begin
                    if not TJSONBool(V).AsBoolean then
                    begin
                        Result := True;
                        Exit;
                    end;
                end
                else if V is TJSONString then
                begin
                    if SameText(Trim(TJSONString(V).Value), 'False') or
                        SameText(Trim(TJSONString(V).Value), 'false') then
                    begin
                        Result := True;
                        Exit;
                    end;
                end;
                {$ENDIF}
            end;
            { Any message, error, error_message, Message, Error or detail that
              is not null or blank (a JSON object in place of a file is an error anyway). }
            if HasText('message') or HasText('error') or HasText('error_message') or
               HasText('Message') or HasText('Error') or HasText('detail') then
            begin
                Result := True;
                Exit;
            end;
            if J.GetValue('success') <> nil then
                Result := True;
        finally
            J.Free;
        end;
    end;

    function ZbFileFeedbackFromJson(JsonContent: string): TZbFileFeedback;
    var
        JsonObj: TZbJSon;
    begin
        JsonObj := TZbJSon.Create(JsonContent);
        try
            Result.Success := ZbSuccessFlagOfBody(JsonContent) = zsfTrue;
            { A success of any other type than a flag is not an answer. }
            if (ZbSuccessFlagOfBody(JsonContent) = zsfNotFlag) and not JsonObj.IsNullValue('success') then
                ZbRaiseFieldType('success');
            Result.Message := JsonObj.GetMessageText('message');
            Result.FileName := JsonObj.GetString('file_name');
            Result.FileId := JsonObj.GetString('file_id');
        finally
            JsonObj.Free;
        end;
    end;

    function ZbFileStatusFromJson(JsonContent: string): TZbFileStatus;
    var
        JsonObj: TZbJSon;
        PercentageAuxArray: TStringDynArray;
        PercentageFormat: TFormatSettings;
    begin
        JsonObj := TZbJSon.Create(JsonContent);
        try
            Result.Success := ZbSuccessFlagOfBody(JsonContent) = zsfTrue;
            { A success of any other type than a flag is not an answer. }
            if (ZbSuccessFlagOfBody(JsonContent) = zsfNotFlag) and not JsonObj.IsNullValue('success') then
                ZbRaiseFieldType('success');
            Result.FileId := JsonObj.GetString('file_id');
            Result.FileName := JsonObj.GetString('file_name');
            Result.FileStatus := JsonObj.GetString('file_status');
            Result.FilePhase2Status := JsonObj.GetString('file_phase_2_status');
            Result.ErrorReason := JsonObj.GetString('error_reason');
            Result.ReturnUrl := JsonObj.GetString('return_url');
            { A null or missing upload_date is no date. }
            if JsonObj.IsNullValue('upload_date') then
                Result.UploadDate := 0
            else
                Result.UploadDate := ISO8601ToDate(JsonObj.GetString('upload_date'));

            { The API writes 45.5 with a dot whatever the locale: parse on a
              private copy of the format, never by changing the global one. }
            {$IFDEF FPC}
            PercentageFormat := DefaultFormatSettings;
            {$ELSE}
            PercentageFormat := FormatSettings;
            {$ENDIF}
            PercentageFormat.DecimalSeparator := '.';
            PercentageFormat.ThousandSeparator := #0;
            // Percentage comes as a string; will parse it to float. A null
            // one is no percentage: -1, as a blank one is.
            if JsonObj.IsNullValue('complete_percentage') then
                Result.CompletePercentage := -1
            else
            begin
                PercentageAuxArray := SplitString(
                    JsonObj.GetString('complete_percentage'), '%'
                );
                { "" and "%" carry no number: -1, as null does. SplitString
                  gives [''] or ['', ''] for them, never an empty array. }
                if (Length(PercentageAuxArray) > 0) and (Trim(PercentageAuxArray[0]) <> '') then
                    Result.CompletePercentage := StrToFloat(PercentageAuxArray[0], PercentageFormat)
                else
                    Result.CompletePercentage := -1;
            end;
        finally
            JsonObj.Free;
        end;
    end;

    function TZbDomainFormatsFromJson(JsonObj: TZbJson): TZbDomainFormats;
    begin
        Result.Format := JsonObj.GetString('format');
        Result.Confidence := JsonObj.GetString('confidence');
    end;

    function TZbFindEmailResponseFromJson(JsonContent: string): TZbFindEmailResponse;
    var
        JsonObj: TZbJSon;
    begin
        JsonObj := TZbJson.Create(JsonContent);
        try
            Result.Email := JsonObj.GetString('email');
            Result.EmailConfidence := JsonObj.GetString('email_confidence');
            Result.Domain := JsonObj.GetString('domain');
            Result.CompanyName := JsonObj.GetString('company_name');
            Result.DidYouMean := JsonObj.GetString('did_you_mean');
            Result.FailureReason := JsonObj.GetString('failure_reason');
        finally
            JsonObj.Free;
        end;
    end;

    function TZbDomainSearchResponseFromJson(JsonContent: string): TZbDomainSearchResponse;
    var
        JsonObj: TZbJSon;
        JArray: TJSONArray;
        IIndex: Integer;
        AListItem: TJSONObject;
        Wrap: TZbJson;
    begin
        JsonObj := TZbJson.Create(JsonContent);
        try
            Result.Domain := JsonObj.GetString('domain');
            Result.CompanyName := JsonObj.GetString('company_name');
            Result.Format := JsonObj.GetString('format');
            Result.Confidence := JsonObj.GetString('confidence');
            Result.DidYouMean := JsonObj.GetString('did_you_mean');
            Result.FailureReason := JsonObj.GetString('failure_reason');

            { A missing or null list is empty. }
            JArray := JsonObj.GetOptionalArray('other_domain_formats');
            if (JArray <> nil) and (JArray.Count > 0) then
            begin
                SetLength(Result.OtherDomainFormats, JArray.Count);
                for IIndex := 0 to JArray.Count - 1 do
                begin
                    {$IFDEF FPC}
                    AListItem := JArray.Objects[IIndex];
                    {$ELSE}
                    AListItem := JArray[IIndex] as TJSONObject;
                    {$ENDIF}
                    Wrap := TZbJson.CreateWrap(AListItem);
                    try
                        Result.OtherDomainFormats[IIndex] := TZbDomainFormatsFromJson(Wrap);
                    finally
                        Wrap.Free;
                    end;
                end;
            end;
        finally
            JsonObj.Free;
        end;
    end;

    function TZbScoreEmailResultFromJson(JsonContent: string): TZbScoreEmailResult;
    var
        JsonObj: TZbJson;
        ScoreValue: TZbJSONValue;
        ScoreText: String;
    begin
        Result.Email := '';
        Result.Score := 0;
        Result.HasScore := False;
        JsonObj := TZbJson.Create(JsonContent);
        try
            Result.Email := JsonObj.GetString('email');
            ScoreValue := JsonObj.GetValue('score');
            {$IFDEF FPC}
            if (ScoreValue <> nil) and not ScoreValue.IsNull then
            {$ELSE}
            if (ScoreValue <> nil) and not ScoreValue.Null then
            {$ENDIF}
            begin
                { A score is an integer or the API's string form of one: a
                  fraction (5.5, "5.5") or other text is not read as one. }
                ScoreText := JsonObj.GetIntegerText('score');
                if not ZbDecimalInteger(ScoreText, Result.Score) then
                    ZbRaiseFieldType('score');
                Result.HasScore := True;
            end;
        finally
            JsonObj.Free;
        end;
    end;

end.

