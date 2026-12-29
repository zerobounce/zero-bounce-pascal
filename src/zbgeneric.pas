unit ZbGeneric;

{$I zboptions.inc}{$H+}

interface

uses
    SysUtils, DateUtils,
    ZbStructures, ZbUtility;

function ZbGetCredits : Integer;
function ZbGetApiUsage : TApiUsage; overload;
function ZbGetApiUsage(StartDate, EndDate: TDate) : TApiUsage; overload;
function ZbActivityData(Email: String): Integer; overload;
{ DaysText is active_in_days as the API sent it, '' for none. The API caps the
  count: '365+' gives 365 as the result and '365+' in DaysText. }
function ZbActivityData(Email: String; out DaysText: String): Integer; overload;
function ZbScoreEmail(Email: String): TZbScoreEmailResult;
function ZbScoreEmailPost(Email: String): TZbScoreEmailResult;
function ZbFindEmailByDomain(Domain, FirstName, MiddleName, LastName: String) : TZbFindEmailResponse; overload;
function ZbFindEmailByDomain(Domain, FirstName, LastName: String) : TZbFindEmailResponse; overload;
function ZbFindEmailByDomain(Domain, FirstName: String) : TZbFindEmailResponse; overload; 
function ZbFindEmailByCompanyName(CompanyName, FirstName, MiddleName, LastName: String) : TZbFindEmailResponse; overload;
function ZbFindEmailByCompanyName(CompanyName, FirstName, LastName: String) : TZbFindEmailResponse; overload;
function ZbFindEmailByCompanyName(CompanyName, FirstName: String) : TZbFindEmailResponse; overload; 
function ZbDomainSearchByDomain(Domain: String) : TZbDomainSearchResponse;
function ZbDomainSearchByCompanyName(CompanyName: String) : TZbDomainSearchResponse;
function ZbFindEmail(Domain, FirstName, MiddleName, LastName: String) : TZbFindEmailResponse; overload; deprecated 'Use ZbFindEmailBy... methods for Email Finder API, or ZbDomainSearchBy... methods for Domain Search API';
function ZbFindEmail(Domain, FirstName, LastName: String) : TZbFindEmailResponse; overload; deprecated 'Use ZbFindEmailBy... methods for Email Finder API, or ZbDomainSearchBy... methods for Domain Search API';
function ZbDomainSearch(Domain: String) : TZbFindEmailResponse; overload; deprecated 'Use ZbFindEmailBy... methods for Email Finder API, or ZbDomainSearchBy... methods for Domain Search API';

procedure Register;

implementation


    { Whether Text is an optional '-' and decimal digits only, in Integer range. }
    function ZbIsIntegerText(const Text: String): Boolean;
    var
        I, Start: Integer;
        Value: Int64;
    begin
        Result := False;
        Start := 1;
        if (Length(Text) > 0) and (Text[1] = '-') then
            Start := 2;
        if Length(Text) < Start then
            Exit;
        for I := Start to Length(Text) do
            if not (Text[I] in ['0'..'9']) then
                Exit;
        Result := TryStrToInt64(Text, Value) and (Value >= Low(Integer)) and (Value <= High(Integer));
    end;

    function ZbGetCredits : Integer;
    var
        CreditsText: String;
        UrlToAccess: string;
        response: TZbRequestResponse;
        error: ZbException;
        Json: TZbJson;
    begin
        UrlToAccess := Concat(ZbBaseUrl(ZbApiBaseURL), ENDPOINT_CREDITS, '?api_key=', EncodeParam(ZbApiKey));
        response := ZBGetRequest(UrlToAccess);
        (* A message alone, such as {"message":"Invalid API key"}, is the
          API's refusal, with the response's status, not a missing field. *)
        ZbRaiseIfNoResult(response);

        // attempt json parsing
        try
            { Credits is an integer, sent as a JSON string ("-1" for a dead
              key, "12345") or as a JSON integer (2375323 in zerobounce.net's
              own example); missing, null, another JSON type
              (a fraction, a boolean), text that is not an integer ("abc",
              "5.0") or a value outside Integer is not an answer. }
            Json := TZbJSon.Create(response.Payload);
            try
                CreditsText := Json.GetIntegerText('Credits');
            finally
                Json.Free;
            end;
            if not ZbIsIntegerText(CreditsText) then
                raise Exception.Create('ZeroBounce returned the field "Credits" missing or with the wrong JSON type.');
            Result := StrToInt(CreditsText);
        except on e: Exception do
            begin
               error := ZbException.FromResponse(e.Message, response);
               error.MarkJsonError;
               raise error;
            end;
        end;
	end;

    function ZbGetApiUsage(StartDate, EndDate: TDate) : TApiUsage;
    var
        ApiUsage: TApiUsage;
        DateAuxString: String;
        UrlToAccess: String;
        response: TZbRequestResponse;
        error: ZbException;
    begin
        UrlToAccess := Concat(ZbBaseUrl(ZbApiBaseURL), ENDPOINT_API_USAGE, '?api_key=', EncodeParam(ZbApiKey));
        DateAuxString := Format(
            '%d-%d-%d',
            [
                YearOf(StartDate),
                MonthOf(StartDate),
                DayOf(StartDate)
            ]
        );
        UrlToAccess := Concat(UrlToAccess, '&start_date=', DateAuxString);
        DateAuxString := Format(
            '%d-%d-%d',
            [
                YearOf(EndDate),
                MonthOf(EndDate),
                DayOf(EndDate)
            ]
        );
        UrlToAccess := Concat(UrlToAccess, '&end_date=', DateAuxString);

        response := ZBGetRequest(UrlToAccess);
        { An empty object or a message alone is not a usage report, whatever
          zeros it reads as. }
        ZbRaiseIfNoResult(response);

        try
            ApiUsage := ZbApiUsageFromJson(response.Payload);
		except on e: Exception do
            begin
               error := ZbException.FromResponse(e.Message, response);
               error.MarkJsonError;
               raise error;
            end;
		end;

        Result := ApiUsage;
	end;

    function ZbGetApiUsage : TApiUsage;
    begin
        Result := ZbGetApiUsage(RecodeYear(Today, 2000), Today);
	end;

    // Returns -1 if no activity data was found for the email
    function ZbScoreEmailFromResponse(const response: TZbRequestResponse): TZbScoreEmailResult;
    var
        error: ZbException;
    begin
        ZbRaiseIfNoResult(response);
        try
            Result := TZbScoreEmailResultFromJson(response.Payload);
        except on e: Exception do
            begin
               error := ZbException.FromResponse(e.Message, response);
               error.MarkJsonError;
               raise error;
            end;
        end;
    end;

    function ZbScoreEmail(Email: String): TZbScoreEmailResult;
    var
        UrlToAccess: String;
        response: TZbRequestResponse;
    begin
        UrlToAccess := Concat(ZbBaseUrl(ZbApiBaseURL), ENDPOINT_SCORE_EMAIL);
        UrlToAccess := Concat(UrlToAccess, '?api_key=', EncodeParam(ZbApiKey));
        UrlToAccess := Concat(UrlToAccess, '&email=', EncodeParam(Email));
        response := ZBGetRequest(UrlToAccess);
        Result := ZbScoreEmailFromResponse(response);
    end;

    function ZbScoreEmailPost(Email: String): TZbScoreEmailResult;
    var
        UrlToAccess, FormBody: String;
        response: TZbRequestResponse;
    begin
        UrlToAccess := Concat(ZbBaseUrl(ZbApiBaseURL), ENDPOINT_SCORE_EMAIL);
        FormBody := Concat(
            'api_key=', EncodeParam(ZbApiKey),
            '&email=', EncodeParam(Email)
        );
        response := ZBFormPostRequest(UrlToAccess, FormBody);
        Result := ZbScoreEmailFromResponse(response);
    end;

    function ZbActivityData(Email: String): Integer;
    var
        DaysText: String;
    begin
        Result := ZbActivityData(Email, DaysText);
    end;

    function ZbActivityData(Email: String; out DaysText: String): Integer;
    var
        UrlToAccess: String;
        ActiveInDaysString: String;
        response: TZbRequestResponse;
        error: ZbException;
        Json: TZbJson;
    begin
        DaysText := '';
        UrlToAccess := Concat(ZbBaseUrl(ZbApiBaseURL), ENDPOINT_ACTIVITY_DATA);
        UrlToAccess := Concat(UrlToAccess, '?api_key=', EncodeParam(ZbApiKey));
        UrlToAccess := Concat(UrlToAccess, '&email=', EncodeParam(Email));
        response := ZBGetRequest(UrlToAccess);
        ZbRaiseIfNoResult(response);

        // attempt json parsing
        Json := nil;
        try
            try
                Json := TZbJSon.Create(response.Payload);
                { A JSON string or a JSON integer, as credits takes either;
                  null or missing is no count. GetIntegerText raises for any
                  other JSON type and keeps the text of a string as it is. }
                if Json.IsNullValue('active_in_days') then
                    ActiveInDaysString := ''
                else
                    ActiveInDaysString := Json.GetIntegerText('active_in_days');
                DaysText := ActiveInDaysString;
                if ActiveInDaysString <> '' then
                begin
                    { LIVE: the count is capped, and sent as '365+'. }
                    if ActiveInDaysString[Length(ActiveInDaysString)] = '+' then
                        SetLength(ActiveInDaysString, Length(ActiveInDaysString) - 1);
                    { As credits: StrToInt would take '+5', ' 5', '$1F' and
                      '0x10'. }
                    if not ZbIsIntegerText(ActiveInDaysString) then
                        raise Exception.Create('ZeroBounce returned the field "active_in_days" missing or with the wrong JSON type.');
                    Result := StrToInt(ActiveInDaysString);
                end
                else
                    Result := -1;
            finally
                Json.Free;
            end;
        except on e: Exception do
            begin
               error := ZbException.FromResponse(e.Message, response);
               error.MarkJsonError;
               raise error;
			end;
		end;
    end;

    function ZbFindEmailByDomain(Domain, FirstName, MiddleName, LastName: String) : TZbFindEmailResponse;
    var
        UrlToAccess: string;
        response: TZbRequestResponse;
        error: ZbException;
    begin
        UrlToAccess := Concat(ZbBaseUrl(ZbApiBaseURL), ENDPOINT_EMAIL_FINDER);
        UrlToAccess := Concat(UrlToAccess, '?api_key=', EncodeParam(ZbApiKey));
        UrlToAccess := Concat(UrlToAccess, '&domain=', EncodeParam(Domain));
        { first_name is optional on guessformat. The two-argument overloads
          pass '' for the names the caller did not give, and sending
          '&first_name=' is a blank field, not an omitted one. }
        if FirstName <> '' then
            UrlToAccess := Concat(UrlToAccess, '&first_name=', EncodeParam(FirstName));
        if MiddleName <> '' then
            UrlToAccess := Concat(UrlToAccess, '&middle_name=', EncodeParam(MiddleName));
        if LastName <> '' then
            UrlToAccess := Concat(UrlToAccess, '&last_name=', EncodeParam(LastName));

        response := ZBGetRequest(UrlToAccess);
        ZbRaiseIfMessageOnly(response);
        try
            Result := TZbFindEmailResponseFromJson(response.Payload);
        except on e: Exception do
            begin
               error := ZbException.FromResponse(e.Message, response);
               error.MarkJsonError;
               raise error;
            end;
        end;
    end;

    function ZbFindEmailByDomain(Domain, FirstName, LastName: String) : TZbFindEmailResponse;
    begin
        Result := ZbFindEmailByDomain(Domain, FirstName, '', LastName);
    end;

    function ZbFindEmailByDomain(Domain, FirstName: String) : TZbFindEmailResponse;
    begin
        Result := ZbFindEmailByDomain(Domain, FirstName, '', '');
    end;

    function ZbFindEmailByCompanyName(CompanyName, FirstName, MiddleName, LastName: String) : TZbFindEmailResponse;
    var
        UrlToAccess: string;
        response: TZbRequestResponse;
        error: ZbException;
    begin
        UrlToAccess := Concat(ZbBaseUrl(ZbApiBaseURL), ENDPOINT_EMAIL_FINDER);
        UrlToAccess := Concat(UrlToAccess, '?api_key=', EncodeParam(ZbApiKey));
        UrlToAccess := Concat(UrlToAccess, '&company_name=', EncodeParam(CompanyName));
        { first_name is optional on guessformat. The two-argument overloads
          pass '' for the names the caller did not give, and sending
          '&first_name=' is a blank field, not an omitted one. }
        if FirstName <> '' then
            UrlToAccess := Concat(UrlToAccess, '&first_name=', EncodeParam(FirstName));
        if MiddleName <> '' then
            UrlToAccess := Concat(UrlToAccess, '&middle_name=', EncodeParam(MiddleName));
        if LastName <> '' then
            UrlToAccess := Concat(UrlToAccess, '&last_name=', EncodeParam(LastName));

        response := ZBGetRequest(UrlToAccess);
        ZbRaiseIfMessageOnly(response);
        try
            Result := TZbFindEmailResponseFromJson(response.Payload);
        except on e: Exception do
            begin
               error := ZbException.FromResponse(e.Message, response);
               error.MarkJsonError;
               raise error;
            end;
        end;
    end;

    function ZbFindEmailByCompanyName(CompanyName, FirstName, LastName: String) : TZbFindEmailResponse;
    begin
        Result := ZbFindEmailByCompanyName(CompanyName, FirstName, '', LastName);
    end;

    function ZbFindEmailByCompanyName(CompanyName, FirstName: String) : TZbFindEmailResponse;
    begin
        Result := ZbFindEmailByCompanyName(CompanyName, FirstName, '', '');
    end;

    function ZbDomainSearchByDomain(Domain: String) : TZbDomainSearchResponse;
    var
        UrlToAccess: string;
        response: TZbRequestResponse;
        error: ZbException;
    begin
        UrlToAccess := Concat(ZbBaseUrl(ZbApiBaseURL), ENDPOINT_EMAIL_FINDER);
        UrlToAccess := Concat(UrlToAccess, '?api_key=', EncodeParam(ZbApiKey));
        UrlToAccess := Concat(UrlToAccess, '&domain=', EncodeParam(Domain));

        response := ZBGetRequest(UrlToAccess);
        ZbRaiseIfMessageOnly(response);
        try
            Result := TZbDomainSearchResponseFromJson(response.Payload);
        except on e: Exception do
            begin
               error := ZbException.FromResponse(e.Message, response);
               error.MarkJsonError;
               raise error;
            end;
        end;
    end;

    function ZbDomainSearchByCompanyName(CompanyName: String) : TZbDomainSearchResponse;
    var
        UrlToAccess: string;
        response: TZbRequestResponse;
        error: ZbException;
    begin
        UrlToAccess := Concat(ZbBaseUrl(ZbApiBaseURL), ENDPOINT_EMAIL_FINDER);
        UrlToAccess := Concat(UrlToAccess, '?api_key=', EncodeParam(ZbApiKey));
        UrlToAccess := Concat(UrlToAccess, '&company_name=', EncodeParam(CompanyName));

        response := ZBGetRequest(UrlToAccess);
        ZbRaiseIfMessageOnly(response);
        try
            Result := TZbDomainSearchResponseFromJson(response.Payload);
        except on e: Exception do
            begin
               error := ZbException.FromResponse(e.Message, response);
               error.MarkJsonError;
               raise error;
            end;
        end;
    end;

    function ZbFindEmail(Domain, FirstName, MiddleName, LastName: String) : TZbFindEmailResponse;
    var
        UrlToAccess: string;
        response: TZbRequestResponse;
        error: ZbException;
    begin
        UrlToAccess := Concat(ZbBaseUrl(ZbApiBaseURL), ENDPOINT_EMAIL_FINDER);
        UrlToAccess := Concat(UrlToAccess, '?api_key=', EncodeParam(ZbApiKey));
        UrlToAccess := Concat(UrlToAccess, '&domain=', EncodeParam(Domain));

        if FirstName <> '' then
            UrlToAccess := Concat(UrlToAccess, '&first_name=', EncodeParam(FirstName));
        if MiddleName <> '' then
            UrlToAccess := Concat(UrlToAccess, '&middle_name=', EncodeParam(MiddleName));
        if LastName <> '' then
            UrlToAccess := Concat(UrlToAccess, '&last_name=', EncodeParam(LastName));

        response := ZBGetRequest(UrlToAccess);
        ZbRaiseIfMessageOnly(response);
        try
            Result := TZbFindEmailResponseFromJson(response.Payload);
		except on e: Exception do
            begin
               error := ZbException.FromResponse(e.Message, response);
               error.MarkJsonError;
               raise error;
            end;
		end;
    end;

    function ZbFindEmail(Domain, FirstName, LastName: String) : TZbFindEmailResponse;
    begin
        Result := ZbFindEmail(Domain, FirstName, '', LastName);
    end;

    function ZbDomainSearch(Domain: String) : TZbFindEmailResponse;
    begin
        Result := ZbFindEmail(Domain, '', '', '');
    end;

    procedure Register;
    begin
    end;

begin
end.

