-- | The question that the project compiler answers about one binary interface.
module Infector.Adapter.InterfaceQuery (interfaceCommand) where

import System.Environment (getEnvironment)
import System.Process (CreateProcess (close_fds, env), proc)

{- | The command that asks the project compiler to read one interface.
The path reaches the compiler only through its environment, so no character of the path becomes code.
-}
interfaceCommand :: FilePath -> FilePath -> IO CreateProcess
interfaceCommand compiler interface = do
    inherited <- getEnvironment
    let environment = (interfaceVariable, interface) : filter ((/= interfaceVariable) . fst) inherited
    pure (proc compiler arguments){env = Just environment, close_fds = True}
  where
    arguments = ["-ignore-dot-ghci", "-package-env", "-", "-no-user-package-db", "-hide-all-packages", "-package", "base", "-package", "ghc", "-e", interfaceQuery]

-- | The variable that names the interface for 'interfaceQuery'.
interfaceVariable :: String
interfaceVariable = "INFECTOR_INTERFACE"

{- | The fixed expression that prints the source fingerprint and each file dependency of the interface as one Haskell value.
GHC 9.14 made both fields optional, so @optional@ accepts both layouts.
A field of any other type counts as absent.
-}
interfaceQuery :: String
interfaceQuery =
    unwords
        [ "do {"
        , "  file <- System.Environment.getEnv " <> show interfaceVariable <> ";"
        , "  e <- GHC.runGhc Nothing GHC.getSession;"
        , "  m <- GHC.Iface.Binary.readBinIface"
        , "    (GHC.Driver.Session.targetProfile (GHC.Driver.Env.hsc_dflags e))"
        , "    (GHC.Driver.Env.hsc_NC e)"
        , "    GHC.Iface.Binary.IgnoreHiWay"
        , "    GHC.Iface.Binary.QuietBinIFace"
        , "    file;"
        , "  let {"
        , "    optional x = Data.Maybe.fromMaybe (Data.Typeable.cast x) (Data.Typeable.cast x);"
        , "    source = optional (GHC.Unit.Module.ModIface.mi_src_hash m) :: Maybe GHC.Fingerprint.Fingerprint;"
        , "    files = optional (GHC.Unit.Module.ModIface.mi_usages m) :: Maybe [GHC.Unit.Module.Deps.Usage]"
        , "  };"
        , "  print"
        , "    ( fmap show source"
        , "    , [ (GHC.Data.FastString.unpackFS path, show hash)"
        , "      | GHC.Unit.Module.Deps.UsageFile"
        , "          { GHC.Unit.Module.Deps.usg_file_path = path"
        , "          , GHC.Unit.Module.Deps.usg_file_hash = hash"
        , "          } <- Data.Maybe.fromMaybe [] files"
        , "      ]"
        , "    )"
        , "}"
        ]
