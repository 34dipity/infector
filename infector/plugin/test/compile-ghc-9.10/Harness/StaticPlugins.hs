{- | A session's static plugins and the load of its targets.
GHC 9.10 runs the static plugins' driver actions only when it also loads a plugin that a flag names.
The load runs them first, as GHC 9.12 and 9.14 do.
-}
module Harness.StaticPlugins (staticPlugin, loadTargets) where

import Control.Monad.IO.Class (liftIO)
import GHC (Ghc, LoadHowMuch (LoadAllTargets), SuccessFlag, getSession, load, setSession)
import GHC.Driver.Env (HscEnv (hsc_plugins))
import GHC.Driver.Plugins (Plugin (driverPlugin), PluginWithArgs, StaticPlugin (StaticPlugin), withPlugins)

-- | A static plugin with these options.
staticPlugin :: PluginWithArgs -> StaticPlugin
staticPlugin = StaticPlugin

-- | Runs each static plugin's driver action in order, then loads every target.
loadTargets :: Ghc SuccessFlag
loadTargets = do
    env <- getSession
    setSession =<< liftIO (withPlugins (hsc_plugins env) driverPlugin env)
    load LoadAllTargets
