-- | The plugin's answer when GHC asks whether a module needs recompiling, which GHC asks without naming a module.
module RecompilationTests (recompilationTests) where

import GHC.Driver.Plugins (Plugin (pluginRecompile), PluginRecompile (ForceRecompile, MaybeRecompile, NoForceRecompile))
import GHC.Fingerprint (Fingerprint)
import Hedgehog (Gen, Property, PropertyT, evalIO, failure, footnote, forAll, property, (/==), (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Infector.Plugin (plugin)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Hedgehog (testProperty)

recompilationTests :: TestTree
recompilationTests =
    testGroup
        "recompilation"
        [ testProperty "answers MaybeRecompile with the same fingerprint for the same option" sameOption
        , testProperty "answers MaybeRecompile with different fingerprints for different options" differentOptions
        ]

sameOption :: Property
sameOption = property $ do
    option <- forAll genOption
    first <- fingerprintFor option
    second <- fingerprintFor option
    first === second

differentOptions :: Property
differentOptions = property $ do
    option <- forAll genOption
    other <- forAll (Gen.filter (/= option) genOption)
    first <- fingerprintFor option
    second <- fingerprintFor other
    first /== second

-- | The fingerprint of the plugin's answer for this one option, which must be 'MaybeRecompile'.
fingerprintFor :: String -> PropertyT IO Fingerprint
fingerprintFor option = do
    answer <- evalIO (pluginRecompile plugin [option])
    case answer of
        MaybeRecompile fingerprint -> pure fingerprint
        ForceRecompile -> unexpected "ForceRecompile"
        NoForceRecompile -> unexpected "NoForceRecompile"
  where
    unexpected :: String -> PropertyT IO Fingerprint
    unexpected name = do
        footnote ("pluginRecompile answered " <> name <> " instead of MaybeRecompile for the option " <> show option)
        failure

-- | Mostly the characters of session paths, with any other character now and then.
genOption :: Gen String
genOption = Gen.string (Range.linear 0 64) (Gen.frequency [(8, Gen.alphaNum), (2, Gen.element "/-._ "), (1, Gen.unicode)])
