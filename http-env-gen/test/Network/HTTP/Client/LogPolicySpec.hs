{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Network.HTTP.Client.LogPolicySpec (spec) where

import Control.Exception (try)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Lazy as LB
import qualified Data.Set as Set
import qualified Data.Text as Text
import Network.HTTP.Client
import Network.HTTP.Client.Internal (Response (..), ResponseClose (..))
import Network.HTTP.Client.LogPolicy
import Network.HTTP.Types (http11, status400, status500)
import Network.Wai (responseLBS)
import qualified Network.Wai.Handler.Warp as Warp
import Test.Syd

spec :: Spec
spec = do
  -- A header of the application's own that carries a credential, which only a
  -- policy extended with it knows to redact.
  let apiKeyPolicy :: LogPolicy
      apiKeyPolicy =
        defaultLogPolicy
          { logPolicyHeadersToRedact = Set.insert "X-Api-Key" defaultHeadersToRedact
          }

  describe "headerLogPolicy" $ do
    it "redacts a standard credential header" $
      headerLogPolicy defaultLogPolicy "Authorization" `shouldBe` HeaderLogPolicyRedactValue

    it "logs a standard header" $
      headerLogPolicy defaultLogPolicy "Content-Type" `shouldBe` HeaderLogPolicyLogValue

    it "drops a header nobody has vouched for" $
      headerLogPolicy defaultLogPolicy "X-Some-New-Header" `shouldBe` HeaderLogPolicyDrop

    it "redacts a header an application added to the redaction list" $
      headerLogPolicy apiKeyPolicy "X-Api-Key" `shouldBe` HeaderLogPolicyRedactValue

    it "logs a header an application vouched for" $
      headerLogPolicy
        defaultLogPolicy {logPolicyHeadersToLog = Set.insert "X-Trace" defaultHeadersToLog}
        "X-Trace"
        `shouldBe` HeaderLogPolicyLogValue

    it "redacts a header on both lists" $
      headerLogPolicy
        defaultLogPolicy {logPolicyHeadersToLog = Set.insert "Authorization" defaultHeadersToLog}
        "Authorization"
        `shouldBe` HeaderLogPolicyRedactValue

  describe "scrubHeadersForLogging" $
    it "applies all three outcomes in one pass" $
      scrubHeadersForLogging
        apiKeyPolicy
        [ ("X-Api-Key", "wnxczrmtabdywlrw"),
          ("Content-Type", "text/plain"),
          ("X-Some-New-Header", "whatever")
        ]
        `shouldBe` [ ("X-Api-Key", "<REDACTED>"),
                     ("Content-Type", "text/plain")
                   ]

  describe "queryParamLogPolicy" $ do
    it "logs a parameter that has been vouched for" $
      queryParamLogPolicy defaultLogPolicy "client_id" `shouldBe` QueryParamLogPolicyLogValue

    it "redacts a known credential" $
      queryParamLogPolicy defaultLogPolicy "client_secret" `shouldBe` QueryParamLogPolicyRedactValue

    it "redacts a parameter nobody has vouched for" $
      queryParamLogPolicy defaultLogPolicy "some_new_parameter" `shouldBe` QueryParamLogPolicyRedactValue

    -- The deny list wins over the allow list, so that vouching for a name on
    -- behalf of one endpoint cannot start logging a credential another sends
    -- under it.
    it "redacts a parameter on the deny list although it is also vouched for" $
      queryParamLogPolicy
        defaultLogPolicy {logPolicyParamsToLog = Set.insert "state" defaultParamsToLog}
        "state"
        `shouldBe` QueryParamLogPolicyRedactValue

  -- Every name here is redacted by the default anyway, so no verdict can tell
  -- whether it is listed.
  -- The list is what says which names are known credentials rather than merely
  -- ones nobody has vouched for, so the contents are what is worth asserting.
  describe "defaultParamsToRedact" $
    it "names exactly the OAuth2 credentials" $
      defaultParamsToRedact
        `shouldBe` Set.fromList
          [ "access_token",
            "client_secret",
            "code",
            "refresh_token",
            "state"
          ]

  -- Asserted whole, because dropping a name from either list changes what
  -- reaches a log and nothing else would notice.
  describe "defaultHeadersToRedact" $
    it "names exactly the standard credential headers" $
      defaultHeadersToRedact
        `shouldBe` Set.fromList ["Authorization", "Cookie", "Proxy-Authorization", "Set-Cookie"]

  describe "defaultHeadersToLog" $
    it "names exactly these headers" $
      defaultHeadersToLog
        `shouldBe` Set.fromList
          [ "Accept",
            "Accept-Charset",
            "Accept-Encoding",
            "Accept-Language",
            "Accept-Ranges",
            "Age",
            "Allow",
            "Cache-Control",
            "Connection",
            "Content-Disposition",
            "Content-Encoding",
            "Content-Language",
            "Content-Length",
            "Content-Location",
            "Content-MD5",
            "Content-Range",
            "Content-Type",
            "Date",
            "ETag",
            "Expect",
            "Expires",
            "From",
            "Host",
            "If-Match",
            "If-Modified-Since",
            "If-None-Match",
            "If-Range",
            "If-Unmodified-Since",
            "Last-Modified",
            "Location",
            "MIME-Version",
            "Max-Forwards",
            "Origin",
            "Pragma",
            "Prefer",
            "Preference-Applied",
            "Proxy-Authenticate",
            "Range",
            "Referer",
            "Retry-After",
            "Server",
            "TE",
            "Trailer",
            "Transfer-Encoding",
            "Upgrade",
            "User-Agent",
            "Vary",
            "Via",
            "WWW-Authenticate",
            "Warning",
            "X-Forwarded-For",
            "X-Forwarded-Host",
            "X-Forwarded-Proto",
            "X-Forwarded-Server",
            "X-Real-IP",
            "X-Request-ID"
          ]

  describe "defaultParamsToLog" $
    it "names exactly the OAuth2 parameters that carry no credential" $
      defaultParamsToLog
        `shouldBe` Set.fromList
          [ "client_id",
            "grant_type",
            "iss",
            "redirect_uri",
            "response_type",
            "scope"
          ]

  describe "scrubQueryForLogging" $ do
    it "redacts the value of a parameter nobody has vouched for" $
      scrubQueryForLogging
        defaultLogPolicy
        [ ("client_id", Just "Iv1.0123456789abcdef"),
          ("client_secret", Just "not-a-real-client-secret")
        ]
        `shouldBe` [ ("client_id", Just "Iv1.0123456789abcdef"),
                     ("client_secret", Just "~REDACTED~")
                   ]

    it "leaves a valueless parameter without a value" $
      scrubQueryForLogging defaultLogPolicy [("someflag", Nothing)]
        `shouldBe` [("someflag", Nothing)]

  -- OAuth2 token endpoints take the client secret and the user's refresh token
  -- as query parameters, and an outbound request may have its URI
  -- written to a log. Rendering a URI looks safe because 'Network.URI's 'Show' does redact something: the
  -- userinfo component. It leaves the query string alone.
  describe "scrubUriForLogging" $ do
    let tokenRequest =
          parseRequest_ $
            concat
              [ "https://github.com/login/oauth/access_token",
                "?client_id=Iv1.0123456789abcdef",
                "&client_secret=not-a-real-client-secret",
                "&grant_type=refresh_token",
                "&refresh_token=ghr_notarealrefreshtoken"
              ]

    it "keeps an OAuth client secret and refresh token out of the rendered URI" $ do
      let rendered = Text.pack $ show $ scrubUriForLogging defaultLogPolicy $ getUri tokenRequest
      Text.isInfixOf "not-a-real-client-secret" rendered `shouldBe` False
      Text.isInfixOf "ghr_notarealrefreshtoken" rendered `shouldBe` False

    -- Dropping the query string altogether would satisfy the test above while
    -- making the logs useless, so pin the whole rendering rather than only the
    -- absence of the secrets.
    it "renders the whole URI with only the vouched-for values left" $
      Text.pack (show (scrubUriForLogging defaultLogPolicy (getUri tokenRequest)))
        `shouldBe` Text.concat
          [ "https://github.com/login/oauth/access_token",
            "?client_id=Iv1.0123456789abcdef",
            "&client_secret=~REDACTED~",
            "&grant_type=refresh_token",
            "&refresh_token=~REDACTED~"
          ]

  describe "scrubHttpException" $ do
    it "redacts the secret header on the request it carries" $ do
      let request =
            defaultRequest
              { host = "api.github.com",
                requestHeaders = [("X-Api-Key", "wnxczrmtabdywlrw")]
              }
      let shown =
            Text.pack $
              show @HttpException $
                scrubHttpException apiKeyPolicy (HttpExceptionRequest request ConnectionTimeout)
      Text.isInfixOf "wnxczrmtabdywlrw" shown `shouldBe` False
      Text.isInfixOf "<REDACTED>" shown `shouldBe` True

    it "redacts the response headers it carries too" $ do
      -- A failure carries the response as well as the request. Without this the
      -- same Set-Cookie is redacted when the call fails through servant and
      -- printed in full when it fails through httpLbsWithRetry.
      let response =
            Response
              { responseStatus = status500,
                responseVersion = http11,
                responseHeaders = [("Set-Cookie", "session=hunter2")],
                responseBody = (),
                responseCookieJar = mempty,
                responseClose' = ResponseClose (pure ()),
                responseOriginalRequest = defaultRequest,
                responseEarlyHints = []
              }
      let shown =
            Text.pack $
              show @HttpException $
                scrubHttpException
                  apiKeyPolicy
                  (HttpExceptionRequest defaultRequest (StatusCodeException response ""))
      Text.isInfixOf "hunter2" shown `shouldBe` False
      Text.isInfixOf "<REDACTED>" shown `shouldBe` True

    -- http-client's Show for a request prints its query string, which is
    -- where an OAuth2 token endpoint takes the client secret and the user's
    -- refresh token. Scrubbing a URI on its own does not cover a request
    -- carried by an exception.
    it "redacts the secrets in the query string of the request it carries" $ do
      let request =
            parseRequest_ $
              concat
                [ "https://github.com/login/oauth/access_token",
                  "?client_id=Iv1.0123456789abcdef",
                  "&client_secret=not-a-real-client-secret",
                  "&grant_type=refresh_token",
                  "&refresh_token=ghr_notarealrefreshtoken"
                ]
      let shown =
            Text.pack $
              show @HttpException $
                scrubHttpException apiKeyPolicy (HttpExceptionRequest request ConnectionTimeout)
      Text.isInfixOf "not-a-real-client-secret" shown `shouldBe` False
      Text.isInfixOf "ghr_notarealrefreshtoken" shown `shouldBe` False
      -- Dropping the query string would satisfy the two above while making the
      -- log line useless, so pin what is left as well.
      Text.isInfixOf "client_id=Iv1.0123456789abcdef" shown `shouldBe` True
      Text.isInfixOf "client_secret=~REDACTED~" shown `shouldBe` True
      Text.isInfixOf "grant_type=refresh_token" shown `shouldBe` True
      Text.isInfixOf "refresh_token=~REDACTED~" shown `shouldBe` True

    -- Two contents rather than one: a scrub that collapsed every content it
    -- does not rewrite to a single constructor would still pass with one.
    let unchangedTest label content =
          it (unwords ["leaves", label, "alone"]) $
            show @HttpException (scrubHttpException apiKeyPolicy (HttpExceptionRequest defaultRequest content))
              `shouldBe` show @HttpException (HttpExceptionRequest defaultRequest content)
    unchangedTest "a connection timeout" ConnectionTimeout
    unchangedTest "a response timeout" ResponseTimeout

  describe "renderHttpExceptionForLogging" $ do
    -- The one way to render one, so a render that reached a log without having
    -- been through the policy first is not something a caller can arrange by
    -- forgetting.
    it "puts the request it carries through the policy itself" $ do
      let request =
            parseRequest_ $
              concat
                [ "https://github.com/login/oauth/access_token",
                  "?client_secret=not-a-real-client-secret",
                  "&refresh_token=ghr_notarealrefreshtoken"
                ]
      let rendered =
            Text.pack $
              renderHttpExceptionForLogging apiKeyPolicy $
                HttpExceptionRequest
                  request {requestHeaders = [("X-Api-Key", "wnxczrmtabdywlrw")]}
                  ConnectionTimeout
      Text.isInfixOf "not-a-real-client-secret" rendered `shouldBe` False
      Text.isInfixOf "ghr_notarealrefreshtoken" rendered `shouldBe` False
      Text.isInfixOf "wnxczrmtabdywlrw" rendered `shouldBe` False

    -- http-client's Show instance for a Request leaves the body out, so a
    -- client that puts its OAuth parameters there rather than in the query
    -- string has never had them logged. Nothing said so, and nothing would
    -- have noticed a client that rendered a request some other way.
    it "never says what was in the request body" $ do
      let request =
            urlEncodedBody
              [ ("client_id", "some-client"),
                ("client_secret", "wnxczrmtabdywlrw"),
                ("grant_type", "authorization_code")
              ]
              defaultRequest
      let rendered =
            Text.pack $
              renderHttpExceptionForLogging apiKeyPolicy $
                HttpExceptionRequest request ConnectionTimeout
      Text.isInfixOf "wnxczrmtabdywlrw" rendered `shouldBe` False

      Text.isInfixOf "TRAILING" rendered `shouldBe` False

    -- http-client cuts the body of its own exceptions to this length before it
    -- throws them, so for those this changes nothing. A client library may
    -- build exceptions of its own.
    it "cuts a body an exception arrived with, however long it was" $ do
      let response =
            Response
              { responseStatus = status500,
                responseVersion = http11,
                responseHeaders = [],
                responseBody = (),
                responseCookieJar = mempty,
                responseClose' = ResponseClose (pure ()),
                responseOriginalRequest = defaultRequest,
                responseEarlyHints = []
              }
      let body = ByteString.concat [ByteString.replicate 1024 0x7a, "TRAILING"]
      let rendered =
            Text.pack $
              renderHttpExceptionForLogging apiKeyPolicy $
                HttpExceptionRequest defaultRequest (StatusCodeException response body)
      Text.count "z" rendered `shouldBe` 1024
      Text.isInfixOf "TRAILING" rendered `shouldBe` False

    -- http-client's Show for a response prints the request it answered, query
    -- string included, and a thrown refusal carries that response.
    -- An OAuth token endpoint that refuses a reused login code answers 400, so
    -- the client secret in the query string reached the log and, through an
    -- internal server error, the user's browser.
    it "keeps the query string secrets out of a refusal thrown for them" $ do
      man <- newManager defaultManagerSettings
      let application _ respond =
            respond $ responseLBS status400 [] "{\"error\":\"invalid_grant\"}"
      Warp.testWithApplication (pure application) $ \serverPort -> do
        request <-
          parseUrlThrow $
            concat
              [ "http://127.0.0.1:",
                show serverPort,
                "/oauth/token",
                "?client_secret=not-a-real-client-secret",
                "&refresh_token=not-a-real-refresh-token"
              ]
        result <- try (httpLbs request man)
        case result of
          Right response ->
            expectationFailure (unwords ["expected a refusal, got", show (responseStatus response)])
          Left err -> do
            let rendered = Text.pack (renderHttpExceptionForLogging apiKeyPolicy err)
            Text.isInfixOf "not-a-real-client-secret" rendered `shouldBe` False
            Text.isInfixOf "not-a-real-refresh-token" rendered `shouldBe` False

  describe "renderResponseForLogging" $ do
    -- The same leak as for a thrown refusal, through a request that hands a
    -- refusal back rather than throwing it.
    it "keeps the query string secrets out of a refusal handed back for them" $ do
      man <- newManager defaultManagerSettings
      let application _ respond =
            respond $ responseLBS status400 [] "{\"error\":\"invalid_grant\"}"
      Warp.testWithApplication (pure application) $ \serverPort -> do
        request <-
          parseRequest $
            concat
              [ "http://127.0.0.1:",
                show serverPort,
                "/oauth/token",
                "?client_secret=not-a-real-client-secret",
                "&refresh_token=not-a-real-refresh-token"
              ]
        response <- httpLbs request man
        let rendered = Text.pack (renderResponseForLogging defaultLogPolicy response)
        Text.isInfixOf "not-a-real-client-secret" rendered `shouldBe` False
        Text.isInfixOf "not-a-real-refresh-token" rendered `shouldBe` False

    -- A response handed back rather than thrown has been through neither the
    -- header scrub nor http-client's body prefix, so both are applied here.
    it "drops a header nobody has vouched for" $ do
      let response =
            Response
              { responseStatus = status500,
                responseVersion = http11,
                responseHeaders = [("Private-Token", "wnxczrmtabdywlrw")],
                responseBody = "{}",
                responseCookieJar = mempty,
                responseClose' = ResponseClose (pure ()),
                responseOriginalRequest = defaultRequest,
                responseEarlyHints = []
              }
      let rendered = Text.pack (renderResponseForLogging defaultLogPolicy response)
      Text.isInfixOf "wnxczrmtabdywlrw" rendered `shouldBe` False
      Text.isInfixOf "Private-Token" rendered `shouldBe` False

    it "redacts a secret it keeps the name of" $ do
      let response =
            Response
              { responseStatus = status500,
                responseVersion = http11,
                responseHeaders = [("Authorization", "Bearer wnxczrmtabdywlrw")],
                responseBody = "{}",
                responseCookieJar = mempty,
                responseClose' = ResponseClose (pure ()),
                responseOriginalRequest = defaultRequest,
                responseEarlyHints = []
              }
      let rendered = Text.pack (renderResponseForLogging defaultLogPolicy response)
      Text.isInfixOf "wnxczrmtabdywlrw" rendered `shouldBe` False
      Text.isInfixOf "<REDACTED>" rendered `shouldBe` True

    -- The same prefix http-client keeps of a thrown non-2xx, so the returned
    -- and thrown paths log the same amount.
    it "keeps the same body prefix http-client would have kept" $ do
      let response =
            Response
              { responseStatus = status500,
                responseVersion = http11,
                responseHeaders = [],
                responseBody = LB.concat [LB.replicate 1024 0x7a, "TRAILING"],
                responseCookieJar = mempty,
                responseClose' = ResponseClose (pure ()),
                responseOriginalRequest = defaultRequest,
                responseEarlyHints = []
              }
      let rendered = Text.pack (renderResponseForLogging defaultLogPolicy response)
      Text.count "z" rendered `shouldBe` 1024

  -- Applications log it in place of a body, so it is output that leaves the
  -- library.
  describe "withheldResponseBody" $
    it "says why the body was left out" $
      withheldResponseBody `shouldBe` "<WITHHELD: may contain a credential>"

  describe "renderBodyForLogging" $
    it "keeps the same prefix of a body as of a response" $ do
      let rendered = renderBodyForLogging (LB.concat [LB.replicate 1024 0x7a, "TRAILING"])
      Text.count "z" (Text.pack rendered) `shouldBe` 1024
      Text.isInfixOf "TRAILING" (Text.pack rendered) `shouldBe` False
