{-# LANGUAGE OverloadedStrings #-}

-- | Dynamic credential surrogates via the local authd Unix socket.
--
-- Adapted from the Garmin connector's credential module (itself a
-- mirror of @dynamic_credentials.py@): a raw HTTP\/1.1 POST to
-- @\/v1\/credentials\/surrogate@ returns an @hsurr:@ surrogate plus a
-- placement for one named connection; Sentinel swaps the surrogate
-- for the real PAT on approved egress to @api.github.com@.
--
-- Unlike Garmin, the credential name is a parameter: each repository
-- has its own connection (@custom.gh-rest-\<repo\>@), resolved from
-- the registry. All gh-rest connections are registered with
-- @bearer_header@ placement, and any other placement is refused
-- here. Surrogate values are never logged or printed.
module GhRest.Credential
  ( Placement (..),
    SurrogateEntry (..),
    apiKeyEntryName,
    parseSurrogateResponse,
    bearerAuthorization,
    authdRequest,
    parseAuthdResponse,
    authdSocketPath,
    fetchBearerSurrogate,
  )
where

import Control.Exception (IOException, try)
import Data.Aeson (Value (..), eitherDecodeStrict, encode, object, (.=))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BSC
import qualified Data.ByteString.Lazy as BL
import Data.Char (isDigit)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)
import qualified Data.Vector as V
import Network.Socket
  ( Family (AF_UNIX),
    SockAddr (SockAddrUnix),
    SocketType (Stream),
    close,
    connect,
    defaultProtocol,
    socket,
  )
import qualified Network.Socket.ByteString as NSB
import System.Environment (lookupEnv)
import System.Timeout (timeout)

import GhRest.Error (ClientError (..))

apiKeyEntryName :: Text
apiKeyEntryName = "access_token"

-- ---------------------------------------------------------------------------
-- Types

data Placement
  = BearerHeader
  | CustomHeader Text
  | UrlPathSegment
  | QueryParam Text
  deriving (Eq, Show)

data SurrogateEntry = SurrogateEntry
  { seSurrogate :: Text,
    sePlacement :: Placement
  }
  deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- Pure: surrogate response parsing (mirrors dynamic_credential_entry)

parseSurrogateResponse :: Text -> ByteString -> Either ClientError SurrogateEntry
parseSurrogateResponse credentialName raw = case eitherDecodeStrict raw of
  Left _ -> Left (CredentialProblem "authd surrogate response was not JSON")
  Right (Object o) -> case KM.lookup (Key.fromText "credentials") o of
    Just (Array entries) -> case filter isWantedEntry (V.toList entries) of
      (Object entry : _) -> entryResult entry
      _ -> missingEntry
    _ -> missingEntry
  Right _ -> missingEntry
  where
    missingEntry =
      Left (CredentialProblem ("missing " <> apiKeyEntryName <> " surrogate for credential " <> credentialName))
    isWantedEntry (Object e) =
      KM.lookup (Key.fromText "name") e == Just (String apiKeyEntryName)
    isWantedEntry _ = False
    entryResult entry =
      case KM.lookup (Key.fromText "surrogate") entry of
        Just (String rawSurrogate)
          | T.isPrefixOf "hsurr:" (T.strip rawSurrogate) ->
              case KM.lookup (Key.fromText "placement") entry of
                Just placementValue -> case parsePlacement placementValue of
                  Right placement ->
                    Right (SurrogateEntry (T.strip rawSurrogate) placement)
                  Left err -> Left err
                Nothing -> unsupportedPlacement Null
        _ ->
          Left
            ( CredentialProblem
                ( "authd returned a non-surrogate value for "
                    <> credentialName
                    <> ":"
                    <> apiKeyEntryName
                )
            )

parsePlacement :: Value -> Either ClientError Placement
parsePlacement value = case value of
  String "bearer_header" -> Right BearerHeader
  Object o
    | Just (String header) <- KM.lookup (Key.fromText "custom_header") o ->
        Right (CustomHeader header)
    | KM.member (Key.fromText "url_path_segment") o -> Right UrlPathSegment
    | Just (String param) <- KM.lookup (Key.fromText "query_param") o ->
        Right (QueryParam param)
    | otherwise -> unsupportedPlacement value
  _ -> unsupportedPlacement value

unsupportedPlacement :: Value -> Either ClientError a
unsupportedPlacement value =
  Left
    ( CredentialProblem
        ( "unsupported credential placement: "
            <> TE.decodeUtf8 (BL.toStrict (encode value))
        )
    )

-- | The Authorization header for a surrogate entry. gh-rest
-- connections are registered as @bearer_header@; anything else
-- cannot put the PAT where GitHub reads it, so it is an error.
bearerAuthorization :: SurrogateEntry -> Either ClientError (Text, Text)
bearerAuthorization entry = case sePlacement entry of
  BearerHeader -> Right ("Authorization", "Bearer " <> seSurrogate entry)
  _ ->
    Left
      ( CredentialProblem
          "gh-rest connections must be registered with bearer_header placement"
      )

-- ---------------------------------------------------------------------------
-- Pure: the authd HTTP exchange

surrogatePath :: Text
surrogatePath = "/v1/credentials/surrogate"

authdRequest :: Text -> ByteString
authdRequest name =
  BS.concat
    [ "POST " <> TE.encodeUtf8 surrogatePath <> " HTTP/1.1\r\n",
      "Host: authd.local\r\n",
      "Content-Type: application/json\r\n",
      "Content-Length: " <> BSC.pack (show (BS.length body)) <> "\r\n",
      "Connection: close\r\n",
      "\r\n",
      body
    ]
  where
    body = BL.toStrict $ encode $ object ["name" .= name]

parseAuthdResponse :: ByteString -> Either ClientError ByteString
parseAuthdResponse raw = case BS.breakSubstring "\r\n\r\n" raw of
  (headerBlock, rest) -> case BS.null rest of
    True -> Left (CredentialProblem "authd returned a malformed HTTP response")
    False ->
      let body = BS.drop 4 rest
          statusLine = fst (BS.breakSubstring "\r\n" headerBlock)
       in case parseStatusLine statusLine of
            Left err -> Left err
            Right status -> case status == 200 of
              True -> Right body
              False ->
                Left
                  ( CredentialProblem
                      ( "authd "
                          <> surrogatePath
                          <> " returned HTTP "
                          <> T.pack (show status)
                          <> ": "
                          <> T.strip (TE.decodeUtf8With lenientDecode body)
                      )
                  )

parseStatusLine :: ByteString -> Either ClientError Int
parseStatusLine line = case T.splitOn " " (TE.decodeUtf8With lenientDecode line) of
  (_ : codeText : _)
    | not (T.null codeText), T.all isDigit codeText ->
        case readDecimal codeText of
          Just n -> Right n
          Nothing -> malformed
  _ -> malformed
  where
    malformed =
      Left
        ( CredentialProblem
            ( "authd returned malformed status: "
                <> TE.decodeUtf8With lenientDecode line
            )
        )

readDecimal :: Text -> Maybe Int
readDecimal text = case reads (T.unpack text) of
  [(n, "")] -> Just n
  _ -> Nothing

-- ---------------------------------------------------------------------------
-- IO: fetch the Bearer surrogate for one named connection

authdSocketPath :: IO FilePath
authdSocketPath = do
  fromEnv <- lookupEnv "JARVIS_AUTHD_SOCK"
  pure (case fromEnv of Just path -> path; Nothing -> "/run/hatch/auth/authd.sock")

-- | Fetch the surrogate for the named connection and check that its
-- placement is @bearer_header@. Returns the surrogate only; the real
-- PAT never appears in this process.
fetchBearerSurrogate :: Text -> IO (Either ClientError Text)
fetchBearerSurrogate credentialName = do
  socketPath <- authdSocketPath
  fetched <- fetchSurrogateEntry socketPath credentialName
  pure $ case fetched of
    Left err -> Left err
    Right entry -> case bearerAuthorization entry of
      Left err -> Left err
      Right (_, headerValue) -> Right (dropBearerPrefix headerValue)
  where
    -- bearerAuthorization built "Bearer <surrogate>"; the client
    -- core re-adds the scheme via withBearerAuth, so keep only the
    -- surrogate itself.
    dropBearerPrefix value = T.drop (T.length "Bearer ") value

fetchSurrogateEntry :: FilePath -> Text -> IO (Either ClientError SurrogateEntry)
fetchSurrogateEntry socketPath credentialName = do
  attempted <- tryIO (timeout 5000000 exchange)
  case attempted of
    Left ioErr -> pure (Left (CredentialProblem (T.pack (show ioErr))))
    Right Nothing -> pure (Left (CredentialProblem "authd surrogate request timed out"))
    Right (Just raw) -> pure (parseAuthdResponse raw >>= parseSurrogateResponse credentialName)
  where
    exchange = do
      sock <- socket AF_UNIX Stream defaultProtocol
      connect sock (SockAddrUnix socketPath)
      NSB.sendAll sock (authdRequest credentialName)
      chunks <- readUntilEof sock []
      close sock
      pure (BS.concat (reverse chunks))
    readUntilEof sock acc = do
      chunk <- NSB.recv sock 65536
      case BS.null chunk of
        True -> pure acc
        False -> readUntilEof sock (chunk : acc)

tryIO :: IO a -> IO (Either IOException a)
tryIO = try
