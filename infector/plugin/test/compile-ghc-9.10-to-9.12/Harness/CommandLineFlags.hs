-- | GHC's parse of command-line flags in a session, which GHC 9.10 and 9.12 report without the session's logger.
module Harness.CommandLineFlags (parseCommandLineFlags) where

import GHC (Ghc)
import GHC.Driver.Errors.Types (DriverMessage)
import GHC.Driver.Session (DynFlags, parseDynamicFlagsCmdLine)
import GHC.Types.Error (Messages)
import GHC.Types.SrcLoc (Located)

-- | The flags after the arguments, the arguments that no flag takes, and the warnings about the arguments.
parseCommandLineFlags :: DynFlags -> [Located String] -> Ghc (DynFlags, [Located String], Messages DriverMessage)
parseCommandLineFlags = parseDynamicFlagsCmdLine
