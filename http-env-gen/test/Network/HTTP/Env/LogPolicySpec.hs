{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Network.HTTP.Env.LogPolicySpec (spec) where

import Control.Exception (try)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Lazy as LB
import qualified Data.Set as Set
import qualified Data.Text as Text
import Network.HTTP.Client
import Network.HTTP.Client.Internal (Response (..), ResponseClose (..))
import Network.HTTP.Env.LogPolicy
import Network.HTTP.Types (http11, status400, status500)
import Network.Wai (responseLBS)
import qualified Network.Wai.Handler.Warp as Warp
import Test.Syd

spec :: Spec
spec = do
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

    it "redacts a parameter on the deny list although it is also vouched for" $
      queryParamLogPolicy
        defaultLogPolicy {logPolicyParamsToLog = Set.insert "state" defaultParamsToLog}
        "state"
        `shouldBe` QueryParamLogPolicyRedactValue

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

  describe "quotaHeaders" $ do
    it "names exactly the headers a spent quota is read from" $
      quotaHeaders
        `shouldBe` Set.fromList
          [ "Retry-After",
            "X-RateLimit-Limit",
            "X-RateLimit-Remaining",
            "X-RateLimit-Reset",
            "X-RateLimit-Resource",
            "X-RateLimit-Used",
            "RateLimit",
            "RateLimit-Limit",
            "RateLimit-Policy",
            "RateLimit-Remaining",
            "RateLimit-Reset"
          ]
    it "is logged by a policy that logs nothing else" $
      map (headerLogPolicy defaultLogPolicy {logPolicyHeadersToLog = Set.empty}) (Set.toList quotaHeaders)
        `shouldBe` map (const HeaderLogPolicyLogValue) (Set.toList quotaHeaders)
    it "is still redacted by a policy that redacts it" $
      headerLogPolicy defaultLogPolicy {logPolicyHeadersToRedact = Set.singleton "Retry-After"} "Retry-After"
        `shouldBe` HeaderLogPolicyRedactValue

  describe "headerLogPolicy" $
    it "logs an idempotency key under a policy that logs nothing else" $
      headerLogPolicy defaultLogPolicy {logPolicyHeadersToLog = Set.empty} "Idempotency-Key"
        `shouldBe` HeaderLogPolicyLogValue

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
    it "scrubs every response of a redirect loop, and keeps them all" $ do
      let response =
            Response
              { responseStatus = status500,
                responseVersion = http11,
                responseHeaders = [("Set-Cookie", "session=hunter2"), ("Location", "/")],
                responseBody = LB.empty,
                responseCookieJar = mempty,
                responseClose' = ResponseClose (pure ()),
                responseOriginalRequest = defaultRequest,
                responseEarlyHints = []
              }
      case scrubHttpException apiKeyPolicy (HttpExceptionRequest defaultRequest (TooManyRedirects [response, response])) of
        HttpExceptionRequest _ (TooManyRedirects scrubbed) ->
          map responseHeaders scrubbed `shouldBe` replicate 2 [("Set-Cookie", "<REDACTED>"), ("Location", "/")]
        _ -> expectationFailure "expected the redirects"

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
      Text.isInfixOf "client_id=Iv1.0123456789abcdef" shown `shouldBe` True
      Text.isInfixOf "client_secret=~REDACTED~" shown `shouldBe` True
      Text.isInfixOf "grant_type=refresh_token" shown `shouldBe` True
      Text.isInfixOf "refresh_token=~REDACTED~" shown `shouldBe` True

    let unchangedTest label content =
          it (unwords ["leaves", label, "alone"]) $
            show @HttpException (scrubHttpException apiKeyPolicy (HttpExceptionRequest defaultRequest content))
              `shouldBe` show @HttpException (HttpExceptionRequest defaultRequest content)
    unchangedTest "a connection timeout" ConnectionTimeout
    unchangedTest "a response timeout" ResponseTimeout

  describe "renderHttpExceptionForLogging" $ do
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

  describe "withheldResponseBody" $
    it "says why the body was left out" $
      withheldResponseBody `shouldBe` "<WITHHELD: may contain a credential>"

  describe "renderBodyForLogging" $
    it "keeps the same prefix of a body as of a response" $ do
      let rendered = renderBodyForLogging (LB.concat [LB.replicate 1024 0x7a, "TRAILING"])
      Text.count "z" (Text.pack rendered) `shouldBe` 1024
      Text.isInfixOf "TRAILING" (Text.pack rendered) `shouldBe` False
