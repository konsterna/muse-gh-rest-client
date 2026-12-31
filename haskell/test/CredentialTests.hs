{-# LANGUAGE OverloadedStrings #-}

module CredentialTests (credentialTests) where

-- Test suite for the gh-rest-client (custom.gh-rest connector).
-- Written BEFORE the implementation (strict TDD): the first run must
-- fail because the GhRest.* modules do not exist yet.
--
-- No test touches the network or a real credential: pure-core tests
-- plus client orchestration over a scripted fake transport.

import qualified Data.ByteString as BS
import Data.Version (makeVersion, showVersion)
import qualified Paths_gh_rest_client
import GhRest.Credential
  ( Placement (..),
    SurrogateEntry (..),
    authdRequest,
    bearerAuthorization,
    parseAuthdResponse,
    parseSurrogateResponse,
  )
import GhRest.Error (ClientError (..))
import GhRest.Version (versionString)
import TestSupport

credentialTests :: [TestCase]
credentialTests =
  [ -- Credential module (adapted from Garmin)
    eq
      "surrogate response parses bearer"
      (Right (SurrogateEntry "hsurr:abc" BearerHeader))
      (parseSurrogateResponse "custom.gh-rest-kvadrat" "{\"credentials\":[{\"name\":\"access_token\",\"surrogate\":\"hsurr:abc\",\"placement\":\"bearer_header\"}]}"),
    isLeft
      "surrogate response rejects other credential name"
      (parseSurrogateResponse "custom.gh-rest-kvadrat" "{\"credentials\":[{\"name\":\"other\",\"surrogate\":\"hsurr:abc\",\"placement\":\"bearer_header\"}]}"),
    isLeft
      "surrogate response rejects non-surrogate"
      (parseSurrogateResponse "custom.gh-rest-kvadrat" "{\"credentials\":[{\"name\":\"access_token\",\"surrogate\":\"real-token\",\"placement\":\"bearer_header\"}]}"),
    eq
      "bearer authorization from entry"
      (Right ("Authorization", "Bearer hsurr:abc"))
      (bearerAuthorization (SurrogateEntry "hsurr:abc" BearerHeader)),
    isLeft
      "bearer authorization rejects custom header placement"
      (bearerAuthorization (SurrogateEntry "hsurr:abc" (CustomHeader "X-Key"))),
    ok
      "authd request shape"
      ( BS.isPrefixOf "POST /v1/credentials/surrogate HTTP/1.1\r\n" (authdRequest "custom.gh-rest-kvadrat")
          && BS.isInfixOf "\"name\":\"custom.gh-rest-kvadrat\"" (authdRequest "custom.gh-rest-kvadrat")
      ),
    eq
      "authd response parses body"
      (Right "{}")
      (parseAuthdResponse "HTTP/1.1 200 OK\r\nContent-Type: application/json\r\n\r\n{}"),
    eq
      "authd response non-200 is error"
      True
      (case parseAuthdResponse "HTTP/1.1 403 Forbidden\r\n\r\nnope" of Left (CredentialProblem _) -> True; _ -> False),
    eq
      "version string renders the program name and version"
      "gh-rest-client 0.2.0"
      (versionString (makeVersion [0, 2, 0])),
    eq
      "version string matches the package version"
      ("gh-rest-client " ++ showVersion Paths_gh_rest_client.version)
      (versionString Paths_gh_rest_client.version)
  ]
