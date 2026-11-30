-- | The compiler plugin that GHC loads into every module of an instrumented build.
module Infector.Plugin (plugin) where

import GHC.Plugins (Plugin (pluginRecompile), defaultPlugin, purePlugin)

-- | Leaves every module unchanged, and lets GHC skip recompiling a module that nothing else changed.
plugin :: Plugin
plugin = defaultPlugin{pluginRecompile = purePlugin}
