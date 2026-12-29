-- | Rendering of the client's version string.
--
-- The version value itself comes from the Cabal package (through
-- the autogen @Paths_gh_rest_client@ module at the call site); this
-- module only fixes the shape of the string the CLI prints for
-- @--version@: the program name, a space, and the dotted version.
module GhRest.Version (versionString) where

import Data.Version (Version, showVersion)

-- | The string printed by @gh-rest-client --version@, for example
-- @gh-rest-client 0.2.0@.
versionString :: Version -> String
versionString version = "gh-rest-client " ++ showVersion version
