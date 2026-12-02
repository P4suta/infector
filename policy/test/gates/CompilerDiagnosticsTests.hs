{-# LANGUAGE OverloadedStrings #-}

{- | The decision over a build's output: the recorded outputs of real builds, the stated rule on single lines, the lines of the findings, and the verdict.
The recorded outputs below @policy/fixtures/compiler-diagnostics@ come from builds with GHC 9.14.1, with their machine paths replaced by paths below @/work@.
-}
module CompilerDiagnosticsTests (compilerDiagnosticsTests) where

import Data.ByteString qualified as ByteString
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient)
import Harness (locateEnvironment)
import Infector.Policy.CompilerDiagnostics (
    CompilerDiagnostic (CompilerDiagnostic),
    Severity (CompilerError, CompilerWarning),
    buildOutputDiagnostic,
    compilerDiagnostics,
    renderCompilerDiagnostic,
 )
import Infector.Policy.Gate (
    Attribution (ToolNamesFiles),
    Diagnostic (Diagnostic),
    Environment (repositoryRoot),
    Executable (Executable),
    Invocation (Invocation),
    Outcome (Completed, Unavailable),
    Output (Output),
    Rejection (Findings, MissingTool),
    Verdict (Accepted, Rejected),
    assessOutput,
 )
import System.Exit (ExitCode (ExitFailure, ExitSuccess))
import System.FilePath ((</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

compilerDiagnosticsTests :: TestTree
compilerDiagnosticsTests = testGroup "compiler diagnostics" [recordedTests, ruleTests, renderingTests, verdictTests]

-- | The text of a recorded output, both streams of the build in the order in which it printed them.
recorded :: FilePath -> IO Text
recorded name = do
    environment <- locateEnvironment
    decodeUtf8Lenient <$> ByteString.readFile (repositoryRoot environment </> "policy" </> "fixtures" </> "compiler-diagnostics" </> name)

missedSpecialisation :: Severity -> [Text] -> Text -> CompilerDiagnostic
missedSpecialisation severity flags file = CompilerDiagnostic file Nothing severity flags

recordedTests :: TestTree
recordedTests =
    testGroup
        "recorded builds"
        [ testCase "finds no diagnostic in the clean build of the whole project, whose parallel jobs print into each other's lines" $ do
            output <- recorded ("accepted" </> "clean-build-of-the-project.log")
            compilerDiagnostics output @?= []
        , testCase "finds the error of a missed specialisation that the project's build printed with status 0, which names a file without a line" $ do
            output <- recorded ("rejected" </> "missed-specialisation-in-the-project.log")
            compilerDiagnostics output
                @?= [missedSpecialisation CompilerError ["-Wmissed-specialisations", "Werror=missed-specialisations"] "test/unit/ResultTests.hs"]
        , testCase "finds the same error in the build of a small package with its own flags, which also ended with status 0" $ do
            output <- recorded ("rejected" </> "missed-specialisation-in-a-small-package.log")
            compilerDiagnostics output
                @?= [missedSpecialisation CompilerError ["-Wmissed-specialisations", "Werror=missed-specialisations"] "Lookup.hs"]
        , testCase "finds a warning with a line and a warning without one in the build of the small package without -Werror" $ do
            output <- recorded ("rejected" </> "warnings-in-a-small-package.log")
            compilerDiagnostics output
                @?= [ CompilerDiagnostic "Lookup.hs" (Just 11) CompilerWarning ["-Wunused-top-binds"]
                    , missedSpecialisation CompilerWarning ["-Wmissed-specialisations"] "Lookup.hs"
                    ]
        , testCase "finds both diagnostics of the small package's build with GHC's colours forced on, which hold no literal header" $ do
            output <- recorded ("rejected" </> "colored-diagnostics-in-a-small-package.log")
            ("\ESC[" `Text.isInfixOf` output, ": error:" `Text.isInfixOf` output, compilerDiagnostics output)
                @?= ( True
                    , False
                    ,
                        [ CompilerDiagnostic "Lookup.hs" (Just 11) CompilerWarning ["-Wunused-top-binds"]
                        , missedSpecialisation CompilerError ["-Wmissed-specialisations", "Werror=missed-specialisations"] "Lookup.hs"
                        ]
                    )
        ]

{- | Examples of the stated rule on single lines, each of them synthetic, since no recorded build of the project printed such a line.
The line of the linker stands for one that GHC printed during a fixture's build under @infector run@, whose output never reaches the @warnings@ gate.
-}
ruleTests :: TestTree
ruleTests =
    testGroup
        "stated rule"
        [ testCase "takes the first line of each form of span and the flags after a code" $
            compilerDiagnostics
                ( "src/A.hs:3:5-9: warning: [GHC-62161] [-Wincomplete-patterns]\n"
                    <> "src/A.hs:(4,5)-(6,2): error: [GHC-83865]\n"
                    <> "src/Boot.hs-boot:2:1: warning: [GHC-38417] [-Wmissing-export-lists]\n"
                    <> "src/Template.lhs:8:1: warning: [-Wunused-matches]\n"
                )
                @?= [ CompilerDiagnostic "src/A.hs" (Just 3) CompilerWarning ["-Wincomplete-patterns"]
                    , CompilerDiagnostic "src/A.hs" (Just 4) CompilerError []
                    , CompilerDiagnostic "src/Boot.hs-boot" (Just 2) CompilerWarning ["-Wmissing-export-lists"]
                    , CompilerDiagnostic "src/Template.lhs" (Just 8) CompilerWarning ["-Wunused-matches"]
                    ]
        , testCase "removes each kind of escape sequence, so a header that one of them splits still counts" $
            compilerDiagnostics
                ( "src/A.hs:3:5: \ESC[1;31m\ESC[2 qerror:\ESC[0m [GHC-83865]\n"
                    <> "src/B.hs:4:1: \ESC]8;;file:///work/B.hs\awarning:\ESC]8;;\a [-Wunused-imports]\n"
                    <> "src/C.hs:5:1: \ESC]8;;file:///work/C.hs\ESC\\warn\ESC]0;title\ESC\\ing: [-Wunused-matches]\n"
                    <> "src/D.hs:6:1: err\ESC7or: [GHC-83865]\n"
                )
                @?= [ CompilerDiagnostic "src/A.hs" (Just 3) CompilerError []
                    , CompilerDiagnostic "src/B.hs" (Just 4) CompilerWarning ["-Wunused-imports"]
                    , CompilerDiagnostic "src/C.hs" (Just 5) CompilerWarning ["-Wunused-matches"]
                    , CompilerDiagnostic "src/D.hs" (Just 6) CompilerError []
                    ]
        , testCase "removes only the escape and the bracket of an operating system command without a terminator, so a header behind it counts" $
            compilerDiagnostics "\ESC]8;;file:///work/A.hs src/A.hs:3:5: error: [GHC-83865]\n"
                @?= [CompilerDiagnostic "src/A.hs" (Just 3) CompilerError []]
        , testCase "keeps the text of an unterminated operating system command before the file that the header then names" $
            -- The escape and the bracket go, the control sequence goes, and the command's text stays in front of the file.
            compilerDiagnostics "\ESC]8;;u\ESC[0mA.hs:1:1: error: x\n"
                @?= [CompilerDiagnostic "8;;uA.hs" (Just 1) CompilerError []]
        , testCase "ends an operating system command at the first bell or escape with a backslash, past an escape with another character" $
            compilerDiagnostics "\ESC]8;;file:///work/\ESC7x\ESC\\src/C.hs:5:1: error: [GHC-83865]\n"
                @?= [CompilerDiagnostic "src/C.hs" (Just 5) CompilerError []]
        , testCase "ends an operating system command at the earlier of a bell and an escape with a backslash, so a header between them counts" $
            compilerDiagnostics
                ( "\ESC]8;;file:///work/A.hs\asrc/A.hs:3:5: error: [GHC-83865] \ESC\\\n"
                    <> "\ESC]8;;file:///work/B.hs\ESC\\src/B.hs:4:1: warning: [-Wunused-imports] \a\n"
                )
                @?= [ CompilerDiagnostic "src/A.hs" (Just 3) CompilerError []
                    , CompilerDiagnostic "src/B.hs" (Just 4) CompilerWarning ["-Wunused-imports"]
                    ]
        , testCase "keeps a header before a control sequence that the end of the line cuts short" $
            compilerDiagnostics "src/D.hs:6:1: warning: [-Wunused-imports]\ESC[1;3\n"
                @?= [CompilerDiagnostic "src/D.hs" (Just 6) CompilerWarning ["-Wunused-imports"]]
        , testCase "finds a header after the text of another job on the same line" $
            compilerDiagnostics "[2 of 3] Compiling Other ( src/Other.hs, Other.o ) src/B.hs:7:1: warning: [GHC-38856] [-Wunused-imports]\n"
                @?= [CompilerDiagnostic "src/B.hs" (Just 7) CompilerWarning ["-Wunused-imports"]]
        , testCase "finds a header at GHC's placeholders for a diagnostic without a file" $
            compilerDiagnostics "<no location info>: warning: [GHC-94817] [-Wdeprecated-flags]\non the commandline: warning: [GHC-53692] [-Wdeprecated-flags]\n"
                @?= [ CompilerDiagnostic "<no location info>" Nothing CompilerWarning ["-Wdeprecated-flags"]
                    , CompilerDiagnostic "on the commandline" Nothing CompilerWarning ["-Wdeprecated-flags"]
                    ]
        , testCase "takes a diagnostic located in the source of a preprocessor like one in a Haskell source file" $
            compilerDiagnostics
                ( "src/Socket.hsc:12:3: warning: [GHC-40910] [-Wunused-top-binds]\n"
                    <> "src/Binding.chs:4:1: error: [GHC-83865]\n"
                    <> "src/Lexer.x:30:7: warning: [-Wincomplete-patterns]\n"
                    <> "src/Parser.y:41:1: warning: [-Wunused-matches]\n"
                    <> "src/Grammar.ly:9:2: warning: [-Wunused-matches]\n"
                    <> "src/Macro.cpphs:2:1: warning: [-Wunused-imports]\n"
                    <> "src/Struct.gc:5:5: error: [GHC-88464]\n"
                )
                @?= [ CompilerDiagnostic "src/Socket.hsc" (Just 12) CompilerWarning ["-Wunused-top-binds"]
                    , CompilerDiagnostic "src/Binding.chs" (Just 4) CompilerError []
                    , CompilerDiagnostic "src/Lexer.x" (Just 30) CompilerWarning ["-Wincomplete-patterns"]
                    , CompilerDiagnostic "src/Parser.y" (Just 41) CompilerWarning ["-Wunused-matches"]
                    , CompilerDiagnostic "src/Grammar.ly" (Just 9) CompilerWarning ["-Wunused-matches"]
                    , CompilerDiagnostic "src/Macro.cpphs" (Just 2) CompilerWarning ["-Wunused-imports"]
                    , CompilerDiagnostic "src/Struct.gc" (Just 5) CompilerError []
                    ]
        , testCase "takes no line of the linker, of cabal, of a C compiler, or of a message's body as a header" $
            compilerDiagnostics
                ( "ld: warning: ignoring duplicate libraries: '-lm'\n"
                    <> "Warning: The package list for 'hackage.haskell.org' is 31 days old.\n"
                    <> "Error: [Cabal-7125]\n"
                    <> "Failed to build missed-specialisation-0.\n"
                    <> "cbits/shim.c:3:7: warning: unused variable 'count' [-Wunused-variable]\n"
                    <> "    Probable fix: add INLINABLE pragma on 'ghc-internal:GHC.Internal.Maybe.$fEqMaybe_$c=='\n"
                    <> "[1 of 1] Compiling Lookup           ( Lookup.hs, /work/scoreboard/dist-newstyle/build/Lookup.o )\n"
                )
                @?= []
        ]

renderingTests :: TestTree
renderingTests =
    testGroup
        "renderCompilerDiagnostic"
        [ testCase "names the file, the line when there is one, the word, and the flags, or says that no flag came" $
            map
                renderCompilerDiagnostic
                [ missedSpecialisation CompilerError ["-Wmissed-specialisations", "Werror=missed-specialisations"] "test/unit/ResultTests.hs"
                , CompilerDiagnostic "Lookup.hs" (Just 11) CompilerWarning ["-Wunused-top-binds"]
                , CompilerDiagnostic "src/A.hs" (Just 4) CompilerError []
                ]
                @?= [ "test/unit/ResultTests.hs: error [-Wmissed-specialisations, Werror=missed-specialisations]"
                    , "Lookup.hs:11: warning [-Wunused-top-binds]"
                    , "src/A.hs:4: error without a flag"
                    ]
        ]

verdictTests :: TestTree
verdictTests =
    testGroup
        "assessOutput"
        [ testCase "refuses a build that exited with status 0 and printed a compiler diagnostic, with the diagnostic's line as the findings" $ do
            output <- recorded ("rejected" </> "missed-specialisation-in-a-small-package.log")
            assessOutput build buildOutputDiagnostic (Completed ExitSuccess (Output "" output))
                @?= Rejected (Findings (Diagnostic "Lookup.hs: error [-Wmissed-specialisations, Werror=missed-specialisations]\n"))
        , testCase "accepts the clean build that exited with status 0" $ do
            output <- recorded ("accepted" </> "clean-build-of-the-project.log")
            assessOutput build buildOutputDiagnostic (Completed ExitSuccess (Output output "")) @?= Accepted
        , testCase "keeps both streams of a failed build as the findings, as for any tool, and names a missing cabal" $
            ( assessOutput build buildOutputDiagnostic (Completed (ExitFailure 1) (Output "Building library\n" "A.hs:1:1: error: [GHC-58481]\n"))
            , assessOutput build buildOutputDiagnostic (Unavailable (Executable "cabal"))
            )
                @?= (Rejected (Findings (Diagnostic "Building library\nA.hs:1:1: error: [GHC-58481]\n")), Rejected (MissingTool (Executable "cabal")))
        ]
  where
    build :: Invocation
    build = Invocation (Executable "cabal") ["build", "all"] "/work/scoreboard" ToolNamesFiles
