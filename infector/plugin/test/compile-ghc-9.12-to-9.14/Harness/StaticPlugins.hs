-- | A session's static plugins and the load of its targets, which GHC 9.12 and 9.14 begin with the static plugins' driver actions.
module Harness.StaticPlugins (staticPlugin, loadTargets) where

import GHC (Ghc, LoadHowMuch (LoadAllTargets), SuccessFlag, load)
import GHC.Driver.Plugins (PluginWithArgs, StaticPlugin (StaticPlugin))

-- | A static plugin with these options, whose driver action GHC has yet to run.
staticPlugin :: PluginWithArgs -> StaticPlugin
staticPlugin argued = StaticPlugin argued False

-- | Loads every target.
loadTargets :: Ghc SuccessFlag
loadTargets = load LoadAllTargets
