{-# LANGUAGE OverloadedStrings #-}

-- | The token registry (@tokens.json@): which vault provider holds
-- the PAT for which repository.
--
-- The registry is the client's only source of credential names. A
-- repository that is not listed, or whose token status is not
-- @verified@, is refused here — before any credential fetch or
-- network call.
module GhRest.Registry
  ( RepoRef,
    mkRepoRef,
    repoOwner,
    repoName,
    unRepoRef,
    TokenStatus (..),
    TokenEntry (..),
    Registry (..),
    parseRegistry,
    lookupToken,
  )
where

import Data.Aeson (Value (..), eitherDecodeStrict)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import Data.ByteString (ByteString)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector as V

import GhRest.Error (ClientError (..))

-- ---------------------------------------------------------------------------
-- Repository reference: exactly @owner/name@, parsed once at the boundary.

newtype RepoRef = RepoRef (Text, Text) deriving (Eq, Show)

mkRepoRef :: Text -> Either ClientError RepoRef
mkRepoRef raw = case T.splitOn "/" raw of
  [owner, name]
    | validPart owner && validPart name -> Right (RepoRef (owner, name))
  _ -> Left (UsageProblem ("invalid repository (expected owner/name): " <> raw))
  where
    validPart part =
      not (T.null part) && T.all (\c -> c /= ' ' && c /= '\t') part

repoOwner :: RepoRef -> Text
repoOwner (RepoRef (owner, _)) = owner

repoName :: RepoRef -> Text
repoName (RepoRef (_, name)) = name

unRepoRef :: RepoRef -> Text
unRepoRef ref = repoOwner ref <> "/" <> repoName ref

-- ---------------------------------------------------------------------------
-- Registry entries

data TokenStatus
  = VerifiedStatus
  | UnverifiedStatus Text
  deriving (Eq, Show)

data TokenEntry = TokenEntry
  { teRepo :: RepoRef,
    teTokenName :: Text,
    teVaultProvider :: Text,
    teStatus :: TokenStatus,
    teIssued :: Maybe Text,
    teExpires :: Maybe Text
  }
  deriving (Eq, Show)

newtype Registry = Registry
  { registryTokens :: [TokenEntry]
  }
  deriving (Eq, Show)

parseRegistry :: ByteString -> Either ClientError Registry
parseRegistry raw = case eitherDecodeStrict raw of
  Left _ -> Left (ParseProblem "registry file was not JSON")
  Right (Object o) -> case KM.lookup (Key.fromText "tokens") o of
    Just (Array entries) -> Registry <$> traverse parseTokenEntry (V.toList entries)
    _ -> Left (ParseProblem "registry file has no \"tokens\" array")
  Right _ -> Left (ParseProblem "registry file was not a JSON object")

parseTokenEntry :: Value -> Either ClientError TokenEntry
parseTokenEntry value = case value of
  Object o -> do
    repoText <- requiredText o "repo"
    repo <- mkRepoRef repoText
    tokenName <- requiredText o "token_name"
    provider <- requiredText o "vault_provider"
    statusText <- requiredText o "status"
    Right
      TokenEntry
        { teRepo = repo,
          teTokenName = tokenName,
          teVaultProvider = provider,
          teStatus = case statusText of
            "verified" -> VerifiedStatus
            other -> UnverifiedStatus other,
          teIssued = optionalText o "issued",
          teExpires = optionalText o "expires"
        }
  _ -> Left (ParseProblem "registry token entry was not an object")

requiredText :: KM.KeyMap Value -> Text -> Either ClientError Text
requiredText o key = case KM.lookup (Key.fromText key) o of
  Just (String text) -> Right text
  _ -> Left (ParseProblem ("registry entry is missing string field \"" <> key <> "\""))

optionalText :: KM.KeyMap Value -> Text -> Maybe Text
optionalText o key = case KM.lookup (Key.fromText key) o of
  Just (String text) -> Just text
  _ -> Nothing

-- | Resolve a repository to its token entry. Refuses unknown
-- repositories and tokens that are not verified; the caller must not
-- fall back to any other credential.
lookupToken :: Registry -> RepoRef -> Either ClientError TokenEntry
lookupToken (Registry entries) ref = case filter (\e -> teRepo e == ref) entries of
  [] -> Left (RegistryProblem ("repository is not in the registry: " <> unRepoRef ref))
  (entry : _) -> case teStatus entry of
    VerifiedStatus -> Right entry
    UnverifiedStatus status ->
      Left
        ( RegistryProblem
            ( "token for " <> unRepoRef ref <> " is not verified (status: " <> status <> ")"
            )
        )
