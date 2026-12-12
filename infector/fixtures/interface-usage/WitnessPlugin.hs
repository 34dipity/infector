module WitnessPlugin (plugin) where

import GHC.Plugins (Plugin (pluginRecompile, typeCheckResultAction), defaultPlugin, purePlugin)
import GHC.Tc.Utils.Monad (addDependentFiles)

plugin :: Plugin
plugin =
    defaultPlugin
        { typeCheckResultAction = \files _ environment -> environment <$ addDependentFiles files
        , pluginRecompile = purePlugin
        }
