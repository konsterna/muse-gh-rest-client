{-# LANGUAGE OverloadedStrings #-}

-- | Error type for the GitHub REST client (custom.gh-rest).
--
-- Expected failures are values, never exceptions. Error text must
-- never contain a PAT or a surrogate: HTTP error bodies come from
-- GitHub (which does not echo credentials) and request headers are
-- never included.
module GhRest.Error
  ( ClientError (..),
    renderError,
  )
where

import Data.Text (Text)
import qualified Data.Text as T

data ClientError
  = -- | The Secure Vault surrogate could not be obtained or applied.
    CredentialProblem Text
  | -- | The HTTP exchange itself failed (DNS, TLS, timeout, ...).
    TransportProblem Text
  | -- | GitHub answered with a non-success HTTP status and body excerpt.
    HttpProblem Int Text
  | -- | A response body or input document did not match the expected shape.
    ParseProblem Text
  | -- | The repo is not in the registry, or its token is not verified.
    RegistryProblem Text
  | -- | The command line or a caller-supplied value was invalid.
    UsageProblem Text
  deriving (Eq, Show)

renderError :: ClientError -> Text
renderError err = case err of
  CredentialProblem msg -> "credential: " <> msg
  TransportProblem msg -> "transport: " <> msg
  HttpProblem status body -> "http " <> T.pack (show status) <> ": " <> body
  ParseProblem msg -> "parse: " <> msg
  RegistryProblem msg -> "registry: " <> msg
  UsageProblem msg -> "usage: " <> msg
