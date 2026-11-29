{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

-- | What may be written to a log about an HTTP request, for both the requests
-- an application serves and the requests it sends. Two things carry
-- credentials: headers, and the query string.
--
-- The policy is opt-in on both: a header nobody has vouched for is dropped
-- rather than logged, and a query parameter nobody has vouched for is redacted
-- rather than logged. Adding either somewhere cannot silently start logging a
-- secret.
--
-- Which names are vouched for, and which are known credentials, is a
-- 'LogPolicy' value. 'defaultLogPolicy' knows the standard ones, and an
-- application extends it with the names its own requests carry.
module Network.HTTP.Client.LogPolicy
  ( LogPolicy (..),
    defaultLogPolicy,
    defaultHeadersToRedact,
    defaultHeadersToLog,
    defaultParamsToRedact,
    defaultParamsToLog,
    HeaderLogPolicy (..),
    headerLogPolicy,
    scrubHeadersForLogging,
    scrubHttpException,
    scrubHttpResponse,
    redactedHeaderValue,
    redactedParamValue,
    QueryParamLogPolicy (..),
    queryParamLogPolicy,
    scrubQueryForLogging,
    scrubUriForLogging,
    renderHttpExceptionForLogging,
    renderResponseForLogging,
    loggedResponseBodyBytes,
    renderBodyForLogging,
    withheldResponseBody,
  )
where

import Control.CircuitBreaker.Numeric (int64ToInt)
import Data.ByteString (ByteString)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Lazy as LB
import Data.Int (Int64)
import Data.Set (Set)
import qualified Data.Set as Set
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TE
import qualified Network.HTTP.Client as HTTP
import qualified Network.HTTP.Client.Internal as HTTP (Response (responseOriginalRequest))
import Network.HTTP.Types (Query, parseQuery, renderQuery)
import Network.HTTP.Types.Header
import Network.URI (URI (..))
import Text.Show.Pretty (ppShow)

-- | The names a log may show, and the names it must redact.
--
-- The redaction sets win over the logging sets, so a name known to carry a
-- credential cannot be vouched for by mistake.
data LogPolicy = LogPolicy
  { -- | Headers logged with 'redactedHeaderValue', so the log still records
    -- that they were present.
    logPolicyHeadersToRedact :: !(Set HeaderName),
    -- | Headers logged as they are.
    -- Any header in neither set is dropped.
    logPolicyHeadersToLog :: !(Set HeaderName),
    -- | Query parameters known to carry a credential.
    --
    -- Every query parameter not vouched for is redacted anyway, so listing
    -- one here changes no verdict on its own.
    -- What it buys is that the names known to carry a credential are written
    -- down, and that a name vouched for on behalf of one endpoint cannot start
    -- printing a secret some other endpoint sends under the same name.
    logPolicyParamsToRedact :: !(Set ByteString),
    -- | Query parameters logged with their values.
    logPolicyParamsToLog :: !(Set ByteString)
  }

-- | The standard names only.
defaultLogPolicy :: LogPolicy
defaultLogPolicy =
  LogPolicy
    { logPolicyHeadersToRedact = defaultHeadersToRedact,
      logPolicyHeadersToLog = defaultHeadersToLog,
      logPolicyParamsToRedact = defaultParamsToRedact,
      logPolicyParamsToLog = defaultParamsToLog
    }

-- | The standard headers that carry credentials.
defaultHeadersToRedact :: Set HeaderName
defaultHeadersToRedact =
  Set.fromList
    [ hAuthorization,
      hCookie,
      hSetCookie,
      hProxyAuthorization
    ]

-- | The standard headers that carry no credential.
defaultHeadersToLog :: Set HeaderName
defaultHeadersToLog =
  Set.fromList
    [ hAccept,
      hAcceptCharset,
      hAcceptEncoding,
      hAcceptLanguage,
      hAcceptRanges,
      hAge,
      hAllow,
      hCacheControl,
      hConnection,
      hContentEncoding,
      hContentLanguage,
      hContentLength,
      hContentLocation,
      hContentMD5,
      hContentRange,
      hContentType,
      hDate,
      hETag,
      hExpect,
      hExpires,
      hFrom,
      hHost,
      hIfMatch,
      hIfModifiedSince,
      hIfNoneMatch,
      hIfRange,
      hIfUnmodifiedSince,
      hLastModified,
      hLocation,
      hMaxForwards,
      hPragma,
      hProxyAuthenticate,
      hRange,
      hReferer,
      hRetryAfter,
      hServer,
      hTE,
      hTrailer,
      hTransferEncoding,
      hUpgrade,
      hUserAgent,
      hVary,
      hVia,
      hWWWAuthenticate,
      hWarning,
      hContentDisposition,
      hMIMEVersion,
      hOrigin,
      hPrefer,
      hPreferenceApplied,
      "X-Request-ID",
      "X-Real-IP",
      "X-Forwarded-For",
      "X-Forwarded-Proto",
      "X-Forwarded-Host",
      "X-Forwarded-Server"
    ]

-- | The OAuth2 query parameters that carry a credential (RFC 6749).
--
-- The client secret is the application's, the refresh and access tokens are a
-- user's, and the authorization code is exchangeable for the latter two.
-- @state@ is the CSRF token of the authorization flow.
defaultParamsToRedact :: Set ByteString
defaultParamsToRedact =
  Set.fromList
    [ "client_secret",
      "refresh_token",
      "access_token",
      "code",
      "state"
    ]

-- | The OAuth2 query parameters that carry no credential (RFC 6749 and
-- RFC 9207).
--
-- The client id is public by design, the rest name the flow, the callback the
-- user is sent back to, and the issuer that claims to have sent that callback.
defaultParamsToLog :: Set ByteString
defaultParamsToLog =
  Set.fromList
    [ "client_id",
      "grant_type",
      "response_type",
      "redirect_uri",
      "scope",
      "iss"
    ]

-- | What to do with one header before it reaches a log sink.
data HeaderLogPolicy
  = -- | Log the value as it is.
    HeaderLogPolicyLogValue
  | -- | Log the name with 'redactedHeaderValue', so the log still records that
    -- the header was present.
    HeaderLogPolicyRedactValue
  | -- | Leave the header out of the log entirely.
    HeaderLogPolicyDrop
  deriving (Show, Eq)

headerLogPolicy :: LogPolicy -> HeaderName -> HeaderLogPolicy
headerLogPolicy policy name
  | name `Set.member` logPolicyHeadersToRedact policy = HeaderLogPolicyRedactValue
  | name `Set.member` logPolicyHeadersToLog policy = HeaderLogPolicyLogValue
  | otherwise = HeaderLogPolicyDrop

-- | Apply 'headerLogPolicy' to a whole header list.
scrubHeadersForLogging :: LogPolicy -> [Header] -> [Header]
scrubHeadersForLogging policy headers = do
  (name, value) <- headers
  case headerLogPolicy policy name of
    HeaderLogPolicyLogValue -> pure (name, value)
    HeaderLogPolicyRedactValue -> pure (name, redactedHeaderValue)
    HeaderLogPolicyDrop -> []

redactedHeaderValue :: ByteString
redactedHeaderValue = "<REDACTED>"

-- | The stand-in for a redacted query parameter value.
--
-- Tilde-delimited rather than angle-bracketed like 'redactedHeaderValue',
-- because this one is written back into a URL and so goes through URL encoding:
-- @<@ and @>@ come out as @%3C@ and @%3E@, which is unreadable in a logged URL.
-- Of the characters RFC 3986 leaves unreserved (@-@, @.@, @_@, @~@), a tilde
-- reads most like a bracket.
redactedParamValue :: ByteString
redactedParamValue = "~REDACTED~"

-- | What to do with one query parameter before it reaches a log sink.
--
-- Only two outcomes, where a header has three. Dropping a parameter would hide
-- that it was there at all, and unlike a header, a query parameter is part of
-- the URI a reader is trying to match against a request they are debugging.
data QueryParamLogPolicy
  = -- | Log the value as it is.
    QueryParamLogPolicyLogValue
  | -- | Log the name with 'redactedParamValue', so the log still records that
    -- the parameter was present.
    QueryParamLogPolicyRedactValue
  deriving (Show, Eq)

-- | The deny list is consulted first, like 'headerLogPolicy' consults the
-- headers to redact first, so a name known to carry a credential cannot be
-- vouched for by mistake.
queryParamLogPolicy :: LogPolicy -> ByteString -> QueryParamLogPolicy
queryParamLogPolicy policy name
  | name `Set.member` logPolicyParamsToRedact policy = QueryParamLogPolicyRedactValue
  | name `Set.member` logPolicyParamsToLog policy = QueryParamLogPolicyLogValue
  | otherwise = QueryParamLogPolicyRedactValue

-- | Apply 'queryParamLogPolicy' to a whole query string.
scrubQueryForLogging :: LogPolicy -> Query -> Query
scrubQueryForLogging policy query = do
  (name, mValue) <- query
  case queryParamLogPolicy policy name of
    QueryParamLogPolicyLogValue -> pure (name, mValue)
    -- A valueless @?flag@ keeps its 'Nothing': there is no value to withhold,
    -- and inventing one would misreport the request.
    QueryParamLogPolicyRedactValue -> pure (name, redactedParamValue <$ mValue)

-- | A URI with its query string put through 'queryParamLogPolicy', for a URI
-- that is about to be rendered into a log.
--
-- Showing one of these is only safe because 'URI's own 'Show' redacts the
-- userinfo component (@user:pass\@host@). It does nothing to the query string,
-- which is how OAuth2 token endpoints take a client secret. Keep rendering the
-- result with 'show' so both halves stay covered.
scrubUriForLogging :: LogPolicy -> URI -> URI
scrubUriForLogging policy uri =
  let query :: Query
      query = parseQuery (TE.encodeUtf8 (Text.pack (uriQuery uri)))
   in uri {uriQuery = Text.unpack (TE.decodeUtf8Lenient (renderQuery True (scrubQueryForLogging policy query)))}

-- | An 'HTTP.HttpException' with the request it carries put through the policy,
-- for exceptions that are about to be rendered into a log.
--
-- Showing one of these verbatim is not safe on its own: http-client's own
-- 'Show' for a request redacts only the headers in that request's
-- @redactHeaders@, which defaults to @Authorization@ alone. Any other header
-- carrying a credential, such as an API key header of the application's own,
-- is printed in full, and so is the whole query string.
--
-- An exception with no request in it is returned unchanged, having nothing to
-- redact.
scrubHttpException :: LogPolicy -> HTTP.HttpException -> HTTP.HttpException
scrubHttpException policy = \case
  HTTP.HttpExceptionRequest request content ->
    HTTP.HttpExceptionRequest (scrubHttpRequest policy request) (scrubHttpExceptionContent policy content)
  e@(HTTP.InvalidUrlException _ _) -> e

-- | Both of the things that carry credentials, because http-client's 'Show'
-- prints both: a request's headers and its query string. An OAuth2 token
-- endpoint takes the client secret and the user's refresh token as query
-- parameters.
scrubHttpRequest :: LogPolicy -> HTTP.Request -> HTTP.Request
scrubHttpRequest policy request =
  let query :: Query
      query = parseQuery (HTTP.queryString request)
   in request
        { HTTP.requestHeaders = scrubHeadersForLogging policy (HTTP.requestHeaders request),
          HTTP.queryString = renderQuery True (scrubQueryForLogging policy query)
        }

-- | A failure carries the response as well as the request, so the response
-- headers go through the policy too. Without this the same @Set-Cookie@ is
-- redacted or not depending on which error type happened to carry it.
--
-- Only the constructor that carries a response is rewritten. The rest are
-- listed by a catch-all rather than enumerated because 'HttpExceptionContent'
-- is http-client's, so a new constructor there is not ours to consider.
scrubHttpExceptionContent :: LogPolicy -> HTTP.HttpExceptionContent -> HTTP.HttpExceptionContent
scrubHttpExceptionContent policy = \case
  HTTP.StatusCodeException response body ->
    HTTP.StatusCodeException (scrubHttpResponse policy response) body
  content -> content

-- | A response with every header nobody has vouched for dropped, and every
-- secret one redacted, and the request it answered put through
-- 'scrubHttpRequest'.
--
-- The request has to be scrubbed here as well because http-client's 'Show'
-- for a response prints the request it answered, query string included.
-- An OAuth2 token endpoint refusing a call answers with a response that
-- carries the client secret that way.
--
-- The body is left alone, because only the caller knows how much of it is worth
-- keeping and a response body is of unbounded size.
scrubHttpResponse :: LogPolicy -> HTTP.Response body -> HTTP.Response body
scrubHttpResponse policy response =
  response
    { HTTP.responseHeaders = scrubHeadersForLogging policy (HTTP.responseHeaders response),
      HTTP.responseOriginalRequest = scrubHttpRequest policy (HTTP.getOriginalRequest response)
    }

-- | An 'HTTP.HttpException' rendered for a log line.
--
-- The one way to render one, so that the question of what an exchange may say
-- about itself is answered here rather than wherever a client happens to fold
-- a failed call into a message.
--
-- The request goes through 'scrubHttpException' here rather than wherever it
-- was caught, so that a credential in it is withheld by this function being
-- the one way to render one, and not by each client having remembered. A
-- second scrub of an already-scrubbed exception costs a redaction of values
-- that are already redacted.
--
-- The request body never appears, because http-client's own 'Show' instance
-- for a 'HTTP.Request' leaves it out.
--
-- The response body does appear, cut to 'loggedResponseBodyBytes'. Keeping some
-- of it is worth more than withholding it, because an error body is the one
-- part of the exchange that says /why/ the call was refused.
--
-- Cut here rather than trusted to arrive short. http-client does read exactly
-- that many bytes into the exception it throws, so for its own exceptions this
-- changes nothing, but a client library may build exceptions of its own, and
-- an invariant this module does not enforce is one a log line would reveal.
renderHttpExceptionForLogging :: LogPolicy -> HTTP.HttpException -> String
renderHttpExceptionForLogging policy =
  ppShow @HTTP.HttpException . cutExceptionBody . scrubHttpException policy

-- | Cut the response body an exception carries to 'loggedResponseBodyBytes'.
--
-- Only the constructor that carries one is rewritten. The rest are left to a
-- catch-all rather than enumerated because 'HTTP.HttpExceptionContent' is
-- http-client's, so a new constructor there is not ours to consider.
cutExceptionBody :: HTTP.HttpException -> HTTP.HttpException
cutExceptionBody = \case
  HTTP.HttpExceptionRequest request (HTTP.StatusCodeException response body) ->
    HTTP.HttpExceptionRequest
      request
      (HTTP.StatusCodeException response (ByteString.take loggedResponseBodyInt body))
  e -> e

-- | 'loggedResponseBodyBytes' where an 'Int' is wanted, which is what the
-- strict body of a status-code exception is indexed by.
loggedResponseBodyInt :: Int
loggedResponseBodyInt = int64ToInt loggedResponseBodyBytes

-- | A response rendered for a log line: headers through the policy, body cut to
-- 'loggedResponseBodyBytes'.
--
-- For a client that hands a non-2xx back rather than throwing it, which is what
-- 'HTTP.httpLbs' does for any request not built with 'HTTP.parseUrlThrow'.
-- Such a response has been through neither of the two things that happen to a
-- thrown one, so without this it reaches a log with every header it arrived
-- with and a body of whatever size the service felt like sending.
renderResponseForLogging :: LogPolicy -> HTTP.Response LB.ByteString -> String
renderResponseForLogging policy response =
  ppShow @(HTTP.Response LB.ByteString) $
    LB.take loggedResponseBodyBytes <$> scrubHttpResponse policy response

-- | As much of a body as a log line may carry, rendered.
--
-- For a caller that holds the body alone rather than the response it came in,
-- which is what a decode failure has.
renderBodyForLogging :: LB.ByteString -> String
renderBodyForLogging = show @LB.ByteString . LB.take loggedResponseBodyBytes

-- | How much of a response body a log line may carry.
--
-- The number http-client itself keeps: @throwErrorStatusCodes@ reads exactly
-- this many bytes into the 'HTTP.StatusCodeException' it throws. Every non-2xx
-- that arrives as an exception is therefore already this short. This
-- constant exists so that a response handed back rather than thrown is cut to
-- the same length, instead of being the one path that logs everything.
loggedResponseBodyBytes :: Int64
loggedResponseBodyBytes = 1024

-- | What stands in for a response body that must not be logged at all.
--
-- For the one shape 'loggedResponseBodyBytes' cannot make safe: a token
-- endpoint answers 200 with the credential in the body, so a response that
-- failed to decode may still be a response with a credential in it, and the
-- credential is at the front. Cutting it keeps it. Only withholding it does
-- not.
withheldResponseBody :: String
withheldResponseBody = "<WITHHELD: may contain a credential>"
