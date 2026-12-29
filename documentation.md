#### Security notes

- A timeout of zero or less is refused before anything is sent: `ZbConnectTimeoutMs` and `ZbReadTimeoutMs` must be greater than 0, or the call raises `ZbException` (`ZbConnectTimeoutMs must be greater than 0`, `ZbReadTimeoutMs must be greater than 0`).
- A URL the SDK sends to (every base URL, and so the whole request) is refused before sending when it holds a backslash, whitespace, a control or invisible character, bytes that are not valid UTF-8, or a non-ASCII character or a `%` in the host; when it has user information (`user@host`), a query string or a fragment (`?`, `#`) in a base URL; or when it is neither `https://` nor plain `http://` to exactly `127.0.0.1`, `localhost` or `[::1]`. The URL itself is never quoted in the message, since it may carry a credential.
- A Warmup download target (the path given to `ZbWarmupDownloadSeeds` or `ZbWarmupDownloadStatistics`) is checked before the request is sent: a path whose last component is empty (it ends in a path separator), `.` or `..`, or that names an existing directory, raises `Could not write <path>`. The file is written to a temporary file beside the target and moved into place, so a failed write leaves a file already there as it was; a symbolic link at the path is written through to the file it points at (a cycle, or more than 40 links, raises and leaves the link alone); the permission bits of a file being replaced are kept, and the temporary file is created with those bits before any data is written. The target's directory is created only once there is something to write.

#### Package's units

The methods implemented in this library can raise `ZbException`.

- __ZbUtility__ - contains utility methods
    - `ZBInitialize` - set the API key (and API base URL) to be used within the all SDK's methods
        ```pascal
            // ApiURL can be ZbApiURLDefault, ZbApiURLUSA, ZbApiURLEU
            ZBInitialize('YOUR__API__KEY', ZbApiURLDefault);

            // or an explicit base URL, for a region the enum does not name
            // or for a local stub. https only - plain http only when the
            // host is exactly 127.0.0.1, localhost or [::1] - and a
            // trailing slash is dropped.
            ZBInitialize('YOUR__API__KEY', 'https://api-au.zerobounce.net/v2');
        ```
    - The API key is per thread: call `ZBInitialize` on every thread that makes requests.
    - `ZbCACertFile` (FPC only) - full path of a PEM CA bundle for TLS verification; see "TLS certificates" below
    - `ZbException` - exception containing data about the response context
- __ZbGeneric__ - contains general purpose methods
    - `ZbGetCredits` (returns integer) - fetch account's credits
    - `ZbGetApiUsage` (returns `TApiUsage`) - fetch account's (overall or specific) API usage
    - `ZbActivityData` (returns integer) - fetch the amount of days an email inbox has been active. The API caps the day count and answers `"365+"`: the result is then 365, and the overload with `out DaysText: String` gives the API's text
    - `ZbFindEmailByDomain` (returns `TZbFindEmailResponse`) - identifies and validates a person’s primary email address via domain
    - `ZbFindEmailByCompanyName` (returns `TZbFindEmailResponse`) - identifies and validates a person’s primary email address via company name
    - `ZbDomainSearchByDomain` (returns `TZbDomainSearchResponse`) - detects possible email address patterns used by a domain
    - `ZbDomainSearchByCompanyName` (returns `TZbDomainSearchResponse`) - detects possible email address patterns used by a company
    - `ZbScoreEmail` / `ZbScoreEmailPost` (return `TZbScoreEmailResult`) - real-time AI scoring over GET or POST
- __ZbValidation__ - fetch validation information about emails
    - `ZbValidateEmail` (returns `TZbValidationResult`) - validate one email
    - `ZbValidateEmail(Email, Ip, Options)` with `TZbValidateOptions` (start from `ZbDefaultValidateOptions`): `DomainInfo := 1` fills `DomainWebsiteExists` (`"true"`, `"false"` or `"unchecked"`) and `DomainRegistrantCompanyName` (a name, or `"not_found"`). `AwaitDomainInfo` (-1 omit, 0, 1; sent as `await`) only takes effect with `DomainInfo = 1`, waits for the slow WHOIS and website lookups, and can add up to about 30 s, so keep the HTTP timeout at 60 s or more (the default is 120 s). It is sent on single validate only, never on `ZbBatchValidateEmails`. The result carries `HasDomainDetectedServices` and `DomainDetectedServices` (`Integrations` and `Services`, each an array of `TZbDetectedService` with `Name`, `Key` and `Category`); `HasDomainDetectedServices` is `False` when the API sends `null` or no field:
      ```pascal
      Options := ZbDefaultValidateOptions;
      Options.DomainInfo := 1;
      Options.AwaitDomainInfo := 1;
      Result := ZbValidateEmail('user@example.com', '', Options);
      if Result.HasDomainDetectedServices then
        for I := 0 to High(Result.DomainDetectedServices.Services) do
          WriteLn(Result.DomainDetectedServices.Services[I].Name);
      ```
    - `ZbBatchValidateEmails` (returns `TZBBatchValidation`) - validate a list of emails
- __ZbBulk__ - bulk email validation or AI scoring (bulk base URL: `https://bulkapi.zerobounce.net/v2`; see [v2 send file](https://www.zerobounce.net/docs/email-validation-api-quickstart/v2-send-file), [v2 file status](https://www.zerobounce.net/docs/email-validation-api-quickstart/v2-file-status), [v2 get file](https://www.zerobounce.net/docs/email-validation-api-quickstart/v2-get-file))
    - `TZbBulkParams` - column indexes and flags for file submit; set `AllowPhase2Specified` and `AllowPhase2` to send `allow_phase_2` on **validation** sendfile only (not AI scoring), and `RemoveDuplicate` for `remove_duplicate`, which is always sent (as in 3.0.x; `False` in a zero-filled record; `RemoveDuplicateSpecified` has no effect). `ReturnUrl`, last in the record, is sent as `return_url` when it is not empty.
    - `TZbGetFileOptions` / `PTZbGetFileOptions` - optional `download_type` and validation-only `activity_data`; pass `@Options` as the second argument to `ZbBulkValidationResultFetch` / `ZbAiScoringResultFetch`, or `nil` for defaults.
    - Constants in __ZbUtility__: `ZB_DOWNLOAD_TYPE_PHASE_1`, `ZB_DOWNLOAD_TYPE_PHASE_2`, `ZB_DOWNLOAD_TYPE_COMBINED`.
    - Bulk Email validation:
        - `ZbBulkValidationFileSubmit` (returns `TZBFileFeedback`) - submit for bulk validation a file contents, containing emails
        - `ZbBulkValidationFileStatusCheck` (returns `TZBFileStatus`) - check the status of a submitted file
        - `ZbBulkValidationResultFetch` (returns `TZBBulkResponse`) - fetch the validation result; optional `Options: PTZbGetFileOptions = nil`
        - `ZbBulkValidationResultDelete` (returns `TZBFileFeedback`) - delete file submitted for bulk validation
    - AI scoring:
        - `ZbAiScoringFileSubmit` (returns `TZBFileFeedback`) - submit for AI scoring a file contents, containing emails
        - `ZbAiScoringFileStatusCheck` (returns `TZBFileStatus`) - check the status of a submitted file
        - `ZbAiScoringResultFetch` (returns `TZBBulkResponse`) - fetch the scoring result; optional `Options: PTZbGetFileOptions = nil` (`activity_data` is not sent for scoring getfile)
        - `ZbAiScoringResultDelete` (returns `TZBFileFeedback`) - delete file submitted for AI scoring
    - A getfile answer that is JSON raises `ZbException`, with the HTTP status in `StatusCode` and the API's message, when it sent one, in `Message`; this includes an HTTP 200. That is a JSON content type in any letter case (`application/json`, `text/json`, or a type ending in `+json`), or a body that is a JSON object or list, including one behind white space, a byte-order mark or a no-break space. An empty body, a body of only that padding, and an HTML page raise `ZbException` as well. A returned `TZBBulkResponse` always has `HasContent` true and `Content` holds the file text; its `Feedback` field is not filled. A response with no `Content-Type` header raises `Http Error: No headers found in response`.
- __ZbPriority3__ - bulk email finder and domain search, filters, the list evaluator, the S3 / SFTP bulk jobs and the Inbox Placement Tester
    - Bulk email finder and domain search, on the bulk root (`https://bulkapi.zerobounce.net`, **no** `/v2`): `ZbSendEmailFinderFile`, `ZbEmailFinderFileStatus`, `ZbEmailFinderResultFetch`, `ZbEmailFinderResultDelete`, and the matching `ZbSendDomainSearchFile` / `ZbDomainSearch...` functions. `ZbSendEmailFinderFile` needs `DomainColumn` and one of `FirstNameColumn` / `FullNameColumn`; with neither name column it is refused before the upload
    - List evaluator: `ZbSendListEvaluatorFile`, `ZbGetListEvaluatorResult` and `ZbSendEvaluatedFile(FileId)`, all three built from their own base URL, `ZbListEvaluatorURL` (`send-evaluated-file/` sits beside it). `ZbSendEvaluatedFile` sends the file id as a **form field**, not as a path segment
    - Filters: `ZbAddFilter(Rule, Target, Value)`, `ZbListFilters(UsePost)`, `ZbDeleteFilter(Rule, Target, Value)`. `Rule` is `allow` or `block`; `Target` is `email`, `domain`, `mx` or `tld`. Both are checked before the request is sent.
    - S3 / SFTP jobs: `ZbListS3Files`, `ZbValidateS3File`, `ZbScoreS3File`, `ZbExportS3File`, `ZbEmailFinderS3File`, `ZbDomainSearchS3File`, `ZbValidateSFTPFile`, `ZbScoreSFTPFile`, `ZbEmailFinderSFTPFile`, `ZbDomainSearchSFTPFile`, `ZbExportSFTPFile`. `TZbBulkFileJobOptions` requires **both** `FileName` and `ReturnUrl` — the live API rejects a job without either, `validateSFTPfile` included, although the docs call its `file_name` optional. `ZbExportSFTPFile` sends `export_path`, not the `export_bucket` that `ZbExportS3File` sends. `TZbValidateS3FileOptions` and `TZbScoreS3FileOptions` require `FileName` and `ReturnUrl` for the same reason; they keep their own records because they also carry `EmailAddressColumn` and, for validate, the name, gender and IP columns.
    - Inbox Placement Tester (its own host, `ZbInboxPlacementURL`): `ZbInboxPlacementProviders`, `ZbInboxPlacementTestTypes`, `ZbCreateInboxPlacementTest`, `ZbInboxPlacementTest`, `ZbListInboxPlacementTests`, `ZbDeleteInboxPlacementTest`, `ZbInboxPlacementWebhook`, `ZbSetInboxPlacementWebhook`. It authenticates with an `Authorization: Bearer` header, takes camelCase JSON bodies, and lists tests from `GET /tests`. These calls spend the account's inbox-test credits. Each returns the raw JSON body; `ZbDeleteInboxPlacementTest` returns an empty string for the API's empty answer to a delete, and an empty 2xx from any other of these calls raises a `ZbException` with the HTTP status. `ZbCreateInboxPlacementTest` caps `Name` at 64 characters (Unicode characters, not bytes), `TestType` is 1, 2 or 3, and type 1 needs a `SenderEmail`. `ZbListInboxPlacementTests` takes `Status` `running` or `finished` and `PageSize` 1-100, sent as `page_size`.
- __ZbWarmup__ - the [Warmup API](https://www.zerobounce.net/docs/warmup-api), a separate product with its own host and its own team-scoped key
    - `ZbWarmupInitialize('YOUR__WARMUP__API__KEY')` - the key goes out in an `API-Key` header. It is **not** the validation key, and `ZBInitialize` stays for that one. The Warmup key is per thread, as the validation key is.
    - Every function returns the raw JSON body, or an empty string for a zero-byte 2xx (HTTP 204 and an empty 200 included).
    - Sending accounts: `ZbWarmupListSendingAccounts`, `ZbWarmupGetSendingAccount`, `ZbWarmupAddSendingAccount`, `ZbWarmupUpdateSendingAccount`, `ZbWarmupDeleteSendingAccount`, `ZbWarmupChangeFromAddress`, `ZbWarmupListFromAddresses`
    - Engagement rules: `ZbWarmupGetEngagementRules`, `ZbWarmupSetEngagementRule`, `ZbWarmupGetCustomEngagement`, `ZbWarmupCreateCustomEngagement`, `ZbWarmupUpdateCustomEngagement`, `ZbWarmupDeleteCustomEngagement`. A standard rule is 0 to 4; a custom rule takes `reply_pct` 5-45, `important_pct` 5-40 and `click_pct` 0-70 and at most `important_pct` x 1.75, all checked before sending.
    - Seeds, progress and statistics: `ZbWarmupGetSeeds`, `ZbWarmupDownloadSeeds`, `ZbWarmupGetSeedCount`, `ZbWarmupGetProgressToday`, `ZbWarmupGetSentToday`, `ZbWarmupGetEmailsPerDay`, `ZbWarmupGetStatistics`, `ZbWarmupGetStatisticsPerDay`, `ZbWarmupGetStatisticsDetailed`, `ZbWarmupDownloadStatistics`, `ZbWarmupGetFromAddressStatistics`. The two download functions return CSV text and save it as well when given a path.
    - Deliverability: `ZbWarmupCheckDomainDmarc(FromAddress[, DkimSelector])` takes an **email address**, not a bare domain, which is what the live API requires; `ZbWarmupTestSmtpConfiguration` stores nothing and answers a failed SMTP login with HTTP 500.
- __ZbStructures__ - contains structures returned by the methods enumerated above (`TZbFileStatus` includes `FilePhase2Status` when the API returns `file_phase_2_status`)


#### TLS certificates (Free Pascal builds)

Since 2.2.0, FPC builds verify the server's TLS certificate and host name, so they need trusted CA certificates. **Breaking** for 2.1.3 users: 2.1.3 did not verify at all. The SDK looks, in order, at:

1. `ZbCACertFile` (unit `ZbUtility`), the full path of a PEM CA bundle;
2. the `SSL_CERT_FILE` environment variable;
3. on Linux, macOS and other Unix systems, the usual bundle paths (`/etc/ssl/certs/ca-certificates.crt`, `/etc/pki/tls/certs/ca-bundle.crt`, `/etc/ssl/ca-bundle.pem`, `/etc/ssl/cert.pem`);
4. `cacert.pem` beside the executable;
5. on Windows, the Windows "ROOT" system certificate store.

If none of them yields a certificate, every request raises a `ZbException` that says so; a `ZbCACertFile` or `SSL_CERT_FILE` naming a file that does not exist raises as well. Verification is never switched off. On Windows, with nothing configured, the SDK uses the certificates in the Windows "ROOT" store. If requests still raise (for example on a machine whose store lacks the root that ZeroBounce's certificate chains to), download a PEM bundle such as https://curl.se/ca/cacert.pem and either save it as `cacert.pem` next to your `.exe`, or point the SDK at it before the first request:

```pascal
uses ZbUtility;

begin
    ZbCACertFile := 'C:\MyApp\cacert.pem';
    ZBInitialize('YOUR__API__KEY');
end.
```

Keep the bundle up to date. Delphi builds use the operating system's TLS stack and ignore `ZbCACertFile`.

#### Usage

##### Delphi

In order to run this package, one must install [Delphi IDE](https://www.embarcadero.com/products/delphi/starter/free-download).

Open Delphi IDE, File > Open, browse for `./packages/ZeroBounce.dpk` (or `./packages/zb.groupproj`), click "Open package".

In order to run example snippets or your own project using the zero-bounce package, first install the package into Delphi:
- open package (described above)
- locate projects window (or CTRL+ALT+F11)
- right click on the project ("ZeroBounce.bpl") > Compile
- right click on the project > Install

After installing, the example projects (`./examples/delphi/Examples.groupproj`) should run successfully. If that still doesn't happen, follow the steps below.

To run the ZeroBounce SDK with any other Dephi project:
- open desired project
- Project > Options (or SHIFT+CTRL+F11) > Packages > Runtime Packages
- enable "Link with runtime packages"
- [optional] click on the three dots from "Runtime packages", browse to `C:\Users\Public\Documents\Embarcadero\Studio\{INSTALLED VERSION}\Bpl`, select "Any file (*.*)" from bottom-right, select `ZeroBounce.bpl` file
- you can now import project's units

##### Free Pascal
In order to run this package, one must install [Lazarus IDE](https://www.lazarus-ide.org/).

Open Lazarus IDE, File > Open, browse for `./packages/zerobounce.lpk` (relative to repository root), click "Open package".

In order to run unit tests, example snippets or your own project with the zero-bounce package, first install it into lazarus:
- open package (described above)
- locate package window (titled with "Package ZeroBounce {version}")
- Compile
- Use > Install

After installing, opening either tests  (`./tests/unit_tests.lpi`) or example snippets (any `*.lpi` file from `./examples/fpc/` folder) should work running.

To run ZeroBounce SDK with any other FPC project:
- open desired project
- Project > Project inspector > Add > New requirement
- pick "ZeroBounce" from the list
- it should now appear in "Required Packages"
- you can now import project's units
