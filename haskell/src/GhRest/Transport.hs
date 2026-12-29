{-# LANGUAGE OverloadedStrings #-}

-- | Imperative shell: execute a 'RequestSpec' with http-client.
-- Adapted from the Garmin connector's transport: redirects are
-- refused on authenticated requests, and the manager carries the
-- environment proxy configuration — direct egress from this VM is
-- unavailable, and the credential-surrogate swap happens on the
-- proxied egress path.
module GhRest.Transport
  ( newHttpSend,
  )
where

import Control.Exception (SomeException, try)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import qualified Data.CaseInsensitive as CI
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Network.HTTP.Client
  ( Manager,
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

import GhRest.Client (HttpSend)
import GhRest.Core (Method (..), RequestSpec (..))
import GhRest.Error (ClientError (..))

newHttpSend :: IO HttpSend
newHttpSend = do
  manager <-
    newTlsManagerWith
      (managerSetProxy (proxyEnvironment Nothing) tlsManagerSettings)
  pure (sendWith manager)

sendWith :: Manager -> HttpSend
sendWith manager spec = do
  attempted <- try (runRequest manager spec)
  case attempted of
    Left err -> pure (Left (TransportProblem (T.pack (show (err :: SomeException)))))
    Right result -> pure result

runRequest :: Manager -> RequestSpec -> IO (Either ClientError (Int, BS.ByteString))
runRequest manager spec = do
  initial <- parseRequest (T.unpack (reqUrl spec))
  let request =
        initial
          { method = case reqMethod spec of
              Get -> "GET"
              Post -> "POST"
              Patch -> "PATCH"
              Delete -> "DELETE",
            requestHeaders =
              [ (CI.mk (TE.encodeUtf8 name), TE.encodeUtf8 value)
                | (name, value) <- reqHeaders spec
              ]
                <> [ (hContentType, "application/json")
                   | reqMethod spec /= Get && not (BS.null (reqBody spec))
                   ],
            requestBody = RequestBodyBS (reqBody spec),
            redirectCount = 0,
            responseTimeout = responseTimeoutMicro (120 * 1000 * 1000)
          }
  response <- httpLbs request manager
  pure
    ( Right
        ( statusCode (responseStatus response),
          BL.toStrict (responseBody response)
        )
    )
