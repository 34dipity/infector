-- | GHC's parse of command-line flags in a session, which GHC 9.14 reports through the session's logger.
module Harness.CommandLineFlags (parseCommandLineFlags) where

import GHC (Ghc)
import GHC.Driver.Errors.Types (DriverMessage)
import GHC.Driver.Session (DynFlags, parseDynamicFlagsCmdLine)
import GHC.Types.Error (Messages)
import GHC.Types.SrcLoc (Located)
import GHC.Utils.Logger (getLogger)

-- | The flags after the arguments, the arguments that no flag takes, and the warnings about the arguments.
parseCommandLineFlags :: DynFlags -> [Located String] -> Ghc (DynFlags, [Located String], Messages DriverMessage)
parseCommandLineFlags initial arguments = do
    logger <- getLogger
    parseDynamicFlagsCmdLine logger initial arguments
