{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import qualified Data.ByteString as BS
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (encodeUtf8)
import SharedGhci.Output
import Test.Tasty
import Test.Tasty.HUnit

main :: IO ()
main =
  defaultMain $
    testGroup
      "unit"
      [ sentinelTests
      , promptStateTests
      , stripAnsiTests
      , renderLineTests
      , cleanTests
      , prepareInputTests
      , summarizeTests
      , fileUriTests
      ]

sentinelTests :: TestTree
sentinelTests =
  testGroup
    "sentinels"
    [ testCase "the typed sentinel never contains its own marker" $
        findCompletion 7 0 (enc (sentinelCommand 7 <> "\r\n")) @?= Nothing
    , testCase "finds a command's output and the prompt that follows" $
        findCompletion 7 1 (logOf "ghci> " "double 21" "42\r\n" 7)
          @?= Just (Completion ["42"] ["ghci>"])
    , testCase "keeps output that has no trailing newline" $
        cOutput <$> findCompletion 7 1 (logOf "ghci> " "putStr \"hi\"" "hi" 7) @?= Just ["hi"]
    , testCase "is Nothing until the marker arrives" $
        findCompletion 7 1 (enc "double 21\r\n42\r\nghci> ") @?= Nothing
    , testCase "ignores markers of other sentinels" $
        findCompletion 8 1 (logOf "ghci> " "double 21" "42\r\n" 7) @?= Nothing
    , testCase "removes a multi-line prompt" $
        cOutput <$> findCompletion 7 1 (logOf "\r\nmulti\r\nprompt> " "double 21" "42\r\n" 7) @?= Just ["42"]
    , testCase "removes a prompt whose number changes" $
        cOutput <$> findCompletion 7 1 (enc ("putStr \"hi\"\r\nhi15 Demo $ " <> sentinelCommand 7 <> "\r\n<<shared-ghci:7>>\r\n16 Demo $ "))
          @?= Just ["hi"]
    , testCase "copes with extra lines after the marker (:set +t)" $
        cOutput <$> findCompletion 7 1 (enc ("double 21\r\n42\r\nghci> " <> sentinelCommand 7 <> "\r\n<<shared-ghci:7>>\r\nit :: ()\r\nghci> "))
          @?= Just ["42"]
    , testCase "drops every echoed input line of multi-line input" $
        cOutput <$> findCompletion 7 4 (logOf "ghci> " ":{\r\nghci| f x =\r\nghci|   x\r\nghci| :}" "" 7) @?= Just []
    , testCase "hides leftovers of an interrupted command" $
        cOutput
          <$> findCompletion 7 1
            ( enc
                ( "length [1..]\r\n^CInterrupted.\r\nghci> " <> sentinelCommand 6 <> "\r\n<<shared-ghci:6>>\r\n"
                    <> "ghci> " <> sentinelCommand 7 <> "\r\n<<shared-ghci:7>>\r\nghci> "
                )
            )
          @?= Just ["^CInterrupted."]
    , testCase "partialOutput drops input echo and sentinel lines" $
        partialOutput 1 (enc ("length [1..]\r\n" <> sentinelCommand 7 <> "\r\nworking\r\n")) @?= ["working", ""]
    , testCase "isSentinelLine recognises echoes and markers only" $
        map isSentinelLine ["ghci> " <> sentinelCommand 3, "<<shared-ghci:3>>", "42", "<<other>>"]
          @?= [True, True, False, False]
    , testCase "trailingLine is the prompt plus unsent input" $
        trailingLine (enc "42\r\n\ESC[1mghci> \ESC[0mmap (+1") @?= "ghci> map (+1"
    ]
  where
    -- What the log holds after typing @input@ and a sentinel at an idle GHCi
    -- (whose prompt was printed before the log offset): the echoed input,
    -- the output, the prompt with the echoed sentinel, the marker, the prompt.
    logOf :: Text -> Text -> Text -> Integer -> BS.ByteString
    logOf prompt input output n =
      enc
        ( input <> "\r\n" <> output <> prompt <> sentinelCommand n <> "\r\n"
            <> "<<shared-ghci:" <> T.pack (show (n :: Integer)) <> ">>\r\n" <> prompt
        )

promptStateTests :: TestTree
promptStateTests =
  testGroup
    "at the prompt?"
    [ testCase "the prompt alone means GHCi is waiting" $
        promptState "ghci>" "ghci>" @?= AtPrompt
    , testCase "text after the prompt is unsent input" $
        promptState "ghci>" "ghci> map (+1" @?= TypedInput "map (+1"
    , testCase "numbers in the prompt may change" $
        promptState "16 Demo $" "17 Demo $" @?= AtPrompt
    , testCase "input after a prompt with a changed number" $
        promptState "16 Demo $" "17 Demo $ x" @?= TypedInput "x"
    , testCase "program output is not the prompt" $
        promptState "ghci>" "Listening on port 8080" @?= NotAtPrompt
    , testCase "an empty last line is not the prompt" $
        promptState "ghci>" "" @?= NotAtPrompt
    , testCase "stty on macOS: echo off" $
        sttyEcho "lflags: -icanon isig iexten -echo echoe -echok echoke -echonl echoctl" @?= Just False
    , testCase "stty on macOS: echo on" $
        sttyEcho "lflags: -icanon isig iexten echo echoe -echok echoke -echonl echoctl" @?= Just True
    , testCase "stty on Linux" $
        sttyEcho "isig icanon iexten echo echoe echok -echonl -noflsh -xcase" @?= Just True
    , testCase "unrecognised stty output" $
        sttyEcho "stty: /dev/ttys9: No such file or directory" @?= Nothing
    ]

stripAnsiTests :: TestTree
stripAnsiTests =
  testGroup
    "stripAnsi"
    [ testCase "leaves plain text alone" $
        stripAnsi "Ok, one module loaded." @?= "Ok, one module loaded."
    , testCase "removes colour codes" $
        stripAnsi "\ESC[1m\ESC[31merror:\ESC[0m bad" @?= "error: bad"
    , testCase "removes cursor movement and line clearing" $
        stripAnsi "a\ESC[2K\ESC[10Db\ESC[?25h" @?= "ab"
    , testCase "removes OSC sequences ended by BEL or ST" $
        stripAnsi "\ESC]0;title\aX\ESC]8;;http://x\ESC\\Y" @?= "XY"
    , testCase "removes charset selection and two-byte escapes" $
        stripAnsi "\ESC(Bx\ESC=y\ESC>z" @?= "xyz"
    , testCase "removes bells and a trailing lone ESC" $
        stripAnsi "a\ab\ESC" @?= "ab"
    ]

renderLineTests :: TestTree
renderLineTests =
  testGroup
    "renderLine"
    [ testCase "carriage return overwrites from the start" $
        renderLine "abc\rX" @?= "Xbc"
    , testCase "backspace moves left" $
        renderLine "abc\b\bX" @?= "aXc"
    , testCase "backspace stops at the start of the line" $
        renderLine "a\b\b\bX" @?= "X"
    , testCase "drops trailing whitespace" $
        renderLine "text   \t" @?= "text"
    , testCase "spaces then backspaces (haskeline redraw) leave the text" $
        renderLine "ab   \b\b\b" @?= "ab"
    ]

cleanTests :: TestTree
cleanTests =
  testGroup
    "clean"
    [ testCase "splits lines and drops CR before LF" $
        clean (enc "ghci> 1+1\r\r\n2\r\n") @?= ["ghci> 1+1", "2", ""]
    , testCase "removes colours inside lines" $
        clean (enc "\ESC[31mError\ESC[0m\r\n") @?= ["Error", ""]
    , testCase "decodes UTF-8" $
        clean (BS.pack [0xE2, 0x80, 0xA2, 0x20, 0x78]) @?= ["\x2022 x"]
    , testCase "NEL ends a line" $
        clean (enc "\ESC[?1h\ESC=ghci> double 21\ESCE\ESC[?1l\ESC>42\r\n") @?= ["ghci> double 21", "42", ""]
    , testCase "applies cursor-left and erase-line redraws" $
        clean (enc "ghci> map (+1\ESC[7D\ESC[K") @?= ["ghci>"]
    , testCase "cursor-left without a count moves one column" $
        clean (enc "abc\ESC[DX") @?= ["abX"]
    , testCase "replaces invalid UTF-8 instead of failing" $
        clean (BS.pack [0x61, 0xFF, 0x62]) @?= ["a\xFFFD\&b"]
    ]

prepareInputTests :: TestTree
prepareInputTests =
  testGroup
    "prepareInput"
    [ testCase "single line is sent as is" $
        prepareInput "map (+1) [1,2]" @?= [["map (+1) [1,2]"]]
    , testCase "empty input gives no units" $
        prepareInput "  \n\n" @?= []
    , testCase "multi-line input is wrapped in :{ :}" $
        prepareInput "f :: Int\nf = 1" @?= [[":{", "f :: Int", "f = 1", ":}"]]
    , testCase "input already wrapped is not wrapped again" $
        prepareInput ":{\nf = 1\n:}" @?= [[":{", "f = 1", ":}"]]
    , testCase "an unclosed :{ block is closed" $
        prepareInput ":{\nf = 1" @?= [[":{", "f = 1", ":}"]]
    , testCase "tabs become spaces" $
        prepareInput "f x =\n\tx" @?= [[":{", "f x =", "    x", ":}"]]
    , testCase "CRLF and surrounding blank lines are handled" $
        prepareInput "\r\n1 +\r\n  2\r\n\r\n" @?= [[":{", "1 +", "  2", ":}"]]
    , testCase "imports and commands are sent separately from code" $
        prepareInput "import Data.Char\n:set -XLambdaCase\n\nf :: Int\nf = 1\n:t f\nord 'a'"
          @?= [ ["import Data.Char"]
              , [":set -XLambdaCase"]
              , [":{", "f :: Int", "f = 1", ":}"]
              , [":t f"]
              , ["ord 'a'"]
              ]
    , testCase "indented lines continue an import" $
        prepareInput "import Data.List\n  ( sort\n  )\nsort [2, 1]"
          @?= [[":{", "import Data.List", "  ( sort", "  )", ":}"], ["sort [2, 1]"]]
    , testCase "a :{ block between other input is kept as is" $
        prepareInput "import Data.Char\n:{\n1 +\n2\n:}\n:t ord"
          @?= [["import Data.Char"], [":{", "1 +", "2", ":}"], [":t ord"]]
    , testCase "independent expressions are sent separately" $
        prepareInput "double 2\ndouble 3\n:t double\nord 'a'\nlength \"x = y\""
          @?= [["double 2"], ["double 3"], [":t double"], ["ord 'a'"], ["length \"x = y\""]]
    , testCase "declarations stay together, expressions after them don't" $
        prepareInput "f :: Int -> Int\nf x\n  | x > 0 = 1\n  | otherwise = 2\n\nf 3\nprint\n  (f 4)"
          @?= [ [":{", "f :: Int -> Int", "f x", "  | x > 0 = 1", "  | otherwise = 2", ":}"]
              , ["f 3"]
              , [":{", "print", "  (f 4)", ":}"]
              ]
    , testCase "binds and lets are sent separately" $
        prepareInput "x <- getLine\nlet y = length x\nprint y"
          @?= [["x <- getLine"], ["let y = length x"], ["print y"]]
    , testCase "a comment goes with the code after it" $
        prepareInput "g = 1\n-- try it\ng + 1"
          @?= [["g = 1"], [":{", "-- try it", "g + 1", ":}"]]
    , testCase "a single multi-line expression is one unit" $
        prepareInput "forM_ [1, 2] $ \\i -> do\n  let j = i\n  print j"
          @?= [[":{", "forM_ [1, 2] $ \\i -> do", "  let j = i", "  print j", ":}"]]
    , testCase "declarations without = or :: are not split off" $
        map chunkKind ["data Void", "class C a", "instance C Int", "makeLenses ''Foo", "$(foo)", "deriving instance Show T"]
          @?= replicate 6 Declaration
    , testCase "chunkKind ignores = in strings, comments, brackets and nested blocks" $
        map chunkKind ["x == y", "f \"=\" -- a = b", "P {a = 1}", "case x of\n  y -> let z = y in z", "'=' : []", "x' /= y"]
          @?= replicate 6 Standalone
    , testCase "unitLabel shows the first line of a unit" $
        map unitLabel [["quad 2"], [":{", "f :: Int", "f = 1", ":}"], [":{", "", "  g", ":}"]]
          @?= [">>> quad 2", ">>> f :: Int ...", ">>> g"]
    , testCase "labelOutput separates units and leaves out empty ones" $
        foldl (\acc (l, o) -> labelOutput (Just l) acc o) [] [("> a", ["1", ""]), ("> b", ["", ""]), ("> c", ["3"])]
          @?= ["> a", "1", "", "> c", "3"]
    , testCase "labelOutput without a label just appends" $
        labelOutput Nothing ["x"] ["y", ""] @?= ["x", "y", ""]
    , testCase "chunkKind recognises comments and pragmas" $
        map chunkKind ["-- just a comment", "{-# INLINE f #-}", "{- a\n -} "] @?= replicate 3 Neutral
    ]

summarizeTests :: TestTree
summarizeTests =
  testGroup
    "summarizeOutput"
    [ testCase "no lines gives a placeholder" $
        summarizeOutput "out.txt" [] @?= "(no output)"
    , testCase "short output is joined unchanged" $
        summarizeOutput "out.txt" ["a", "", "b"] @?= "a\n\nb"
    , testCase "trimBlankLines drops blank lines at both ends only" $
        trimBlankLines ["", "", "a", "", "b", ""] @?= ["a", "", "b"]
    , testCase "output at the limit is not cut" $
        length (T.lines (summarizeOutput "out.txt" (numbered maxLines))) @?= maxLines
    , testCase "long output keeps head and tail with a note" $ do
        let out = T.lines (summarizeOutput "out.txt" (numbered 1000))
        length out @?= headLines + 3 + tailLines
        take 2 out @?= ["1", "2"]
        last out @?= "1000"
        out !! headLines @?= ""
        out !! (headLines + 1)
          @?= "... [640 lines omitted; full output (1000 lines) saved to out.txt] ..."
        out !! (headLines + 3) @?= T.pack (show (1000 - tailLines + 1))
    ]
  where
    numbered n = map (T.pack . show) [1 .. n :: Int]

fileUriTests :: TestTree
fileUriTests =
  testGroup
    "fileUriPath"
    [ testCase "a plain file URI" $
        fileUriPath "file:///Users/me/project" @?= Just "/Users/me/project"
    , testCase "percent-encoded characters, including UTF-8" $
        fileUriPath "file:///home/me/My%20Proj%C3%A9t" @?= Just "/home/me/My Proj\233t"
    , testCase "localhost is this machine" $
        fileUriPath "file://localhost/srv/x" @?= Just "/srv/x"
    , testCase "other hosts and schemes are not local paths" $
        map fileUriPath ["file://server/share", "https://example.com/x", "/plain/path"] @?= [Nothing, Nothing, Nothing]
    ]

-- | Test logs are written as text and encoded the way a terminal would.
enc :: Text -> BS.ByteString
enc = encodeUtf8
