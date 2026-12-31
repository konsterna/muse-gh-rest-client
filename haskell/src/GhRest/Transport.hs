{-# LANGUAGE OverloadedStrings #-}

-- | Imperative shell: execute a 'RequestSpec' with http-client.
-- Adapted from the Garmin connector's transport: redirects are
-- refused on authenticated requests, and the manager carries the
-- environment proxy configuration — direct egress from this VM is
-- unavailable, and the credential-surrogate swap happens on the
-- proxied egress path.
--
-- Downloads (Actions logs) use a second path, 'newHttpDownload':
-- it reports the response (status, headers, body) without following
-- redirects, so "GhRest.Client" can follow the logs redirect itself
-- and keep the Authorization header off every hop after the first.
-- http-client signals an unfollowed redirect in one of two ways
-- depending on the response — the response itself, or a
-- 'TooManyRedirects' exception carrying the response history — and
-- both are handled.
module GhRest.Transport
  ( newHttpSend,
    newHttpDownload,
  )
where

import Control.Exception (SomeException, try)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import qualified Data.CaseInsensitive as CI
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Network.HTTP.Client
  ( HttpException (..),
    HttpExceptionContent (..),
    Manager,
    Request (..),
    RequestBody (..),
    Response (..),
    httpLbs,
    managerSetProxy,
    parseRequest,
    proxyEnvironment,
    responseTimeoutMicro,
  )
import Network.HTTP.Client.TLS (newTlsManagerWith, tlsManagerSettings)
import Network.HTTP.Types (hContentType, statusCode)

import GhRest.Client (HttpDownload, HttpSend)
import GhRest.Core (Method (..), RequestSpec (..))
import GhRest.Error (ClientError (..))

newManager :: IO Manager
newManager =
  newTlsManagerWith
    (managerSetProxy (proxyEnvironment Nothing) tlsManagerSettings)

newHttpSend :: IO HttpSend
newHttpSend = sendWith <$> newManager

sendWith :: Manager -> HttpSend
sendWith manager spec = do
  attempted <- try (runRequest manager spec)
  case attempted of
    Left err -> pure (Left (TransportProblem (T.pack (show (err :: SomeException)))))
    Right result -> pure result

methodBytes :: Method -> BS.ByteString
methodBytes m = case m of
  Get -> "GET"
  Post -> "POST"
  Patch -> "PATCH"
  Delete -> "DELETE"

buildRequest :: RequestSpec -> Int -> IO Request
buildRequest spec timeoutSeconds = do
  initial <- parseRequest (T.unpack (reqUrl spec))
  pure
    initial
      { method = methodBytes (reqMethod spec),
        requestHeaders =
          [ (CI.mk (TE.encodeUtf8 name), TE.encodeUtf8 value)
            | (name, value) <- reqHeaders spec
          ]
            <> [ (hContentType, "application/json")
               | reqMethod spec /= Get && not (BS.null (reqBody spec))
               ],
        requestBody = RequestBodyBS (reqBody spec),
        redirectCount = 0,
        responseTimeout = responseTimeoutMicro (timeoutSeconds * 1000 * 1000)
      }

runRequest :: Manager -> RequestSpec -> IO (Either ClientError (Int, BS.ByteString))
runRequest manager spec = do
  request <- buildRequest spec 120
  response <- httpLbs request manager
  pure
    ( Right
        ( statusCode (responseStatus response),
          BL.toStrict (responseBody response)
        )
    )

-- ---------------------------------------------------------------------------
-- Downloads

newHttpDownload :: IO HttpDownload
newHttpDownload = downloadWith <$> newManager

downloadWith :: Manager -> HttpDownload
downloadWith manager spec = do
  attempted <- try (runDownload manager spec)
  case attempted of
    Left err -> pure (Left (TransportProblem (T.pack (show (err :: SomeException)))))
    Right result -> pure result

runDownload ::
  Manager ->
  RequestSpec ->
  IO (Either ClientError (Int, [(BS.ByteString, BS.ByteString)], BS.ByteString))
runDownload manager spec = do
  request <- buildRequest spec 300
  attempted <- try (httpLbs request manager)
  case attempted of
    Right response -> pure (Right (responseTriple response))
    Left (HttpExceptionRequest _ (TooManyRedirects responses)) ->
      case lastMay responses of
        Just response -> pure (Right (responseTriple response))
        Nothing -> pure (Left (TransportProblem "redirect response had no history"))
    Left other ->
      pure (Left (TransportProblem (T.pack (show (other :: HttpException)))))
  where
    responseTriple response =
      ( statusCode (responseStatus response),
        [ (CI.original name, value) | (name, value) <- responseHeaders response ],
        BL.toStrict (responseBody response)
      )
    lastMay values = case reverse values of
      (value : _) -> Just value
      [] -> Nothing
