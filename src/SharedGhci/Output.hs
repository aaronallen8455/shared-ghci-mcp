{-# LANGUAGE OverloadedStrings #-}

-- | Pure helpers: marking the end of a command's output, turning raw terminal
-- output into plain text, preparing input to send, and shortening long output.
--
-- After each command the server types a /sentinel/ line,
--
-- > System.IO.putStrLn "<<shared-ghci:\&17>>"
--
-- which GHCi runs once the command has finished, printing the /marker/
-- @<<shared-ghci:17>>@. The @\\&@ (an empty escape) means the echoed input
-- never looks like the marker, and nothing depends on what GHCi's prompt is.
module SharedGhci.Output
  ( -- * Sentinels
    sentinelCommand
  , sentinelMarker
  , isSentinelLine
  , Completion (..)
  , findCompletion
  , partialOutput
  , trailingLine
    -- * Is GHCi at its prompt?
  , PromptState (..)
  , promptState
  , sttyEcho
    -- * Cleaning terminal output
  , decodeLenient
  , clean
  , stripAnsi
  , renderLine
    -- * Input
  , prepareInput
  , unitLabel
  , labelOutput
  , ChunkKind (..)
  , chunkKind
    -- * Long output
  , maxLines
  , headLines
  , tailLines
  , trimBlankLines
  , summarizeOutput
    -- * Workspace folders
  , fileUriPath
    -- * Utilities
  , lastN
  ) where

import qualified Data.ByteString as BS
import Data.Char (digitToInt, isAlpha, isAlphaNum, isDigit, isHexDigit, isSpace)
import Data.Foldable (toList)
import Data.List (dropWhileEnd)
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Sequence as Seq
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (decodeUtf8With, encodeUtf8)
import Data.Text.Encoding.Error (lenientDecode)

------------------------------------------------------------------------------
-- Sentinels

sentinelTag :: Text
sentinelTag = "<<shared-ghci:"

-- | What the typed sentinel line looks like up to its number, as echoed.
sentinelEchoPrefix :: Text
sentinelEchoPrefix = "System.IO.putStrLn \"" <> sentinelTag <> "\\&"

-- | The line to type after a command.
sentinelCommand :: Integer -> Text
sentinelCommand n = sentinelEchoPrefix <> tshow n <> ">>\""

-- | What GHCi prints when it runs @sentinelCommand n@.
sentinelMarker :: Integer -> BS.ByteString
sentinelMarker n = encodeUtf8 (sentinelTag <> tshow n <> ">>")

-- | Is this cleaned line an echo of any sentinel, or any sentinel's output?
-- (Used to hide them; markers of earlier, interrupted commands can show up.)
isSentinelLine :: Text -> Bool
isSentinelLine l = sentinelEchoPrefix `T.isInfixOf` l || isMarker (T.strip l)
  where
    isMarker s = sentinelTag `T.isPrefixOf` s && ">>" `T.isSuffixOf` s

-- | A finished command.
data Completion = Completion
  { cOutput :: [Text]
  -- ^ the command's output, without the echoed input, sentinel or prompt
  , cPrompt :: [Text]
  -- ^ lines GHCi printed after the marker: its next prompt (possibly
  -- incomplete if read too soon), and any lines such as @it :: ()@ before it
  }
  deriving (Eq, Show)

-- | Look for sentinel @n@'s marker in the bytes logged since a command was
-- sent. @echoed@ is how many input lines were typed before the sentinel;
-- GHCi echoes each on its own line, and they are dropped.
findCompletion :: Integer -> Int -> BS.ByteString -> Maybe Completion
findCompletion n echoed dat
  | BS.null rest = Nothing
  | otherwise = Just (Completion (removeEcho (drop echoed (clean pre))) promptLs)
  where
    marker = sentinelMarker n
    (pre, rest) = BS.breakSubstring marker dat
    -- the first cleaned line is the remainder of the marker's own line
    promptLs = drop 1 (clean (BS.drop (BS.length marker) rest))

    -- @pre@ ends with GHCi's prompt followed by the echoed sentinel. Text
    -- before the prompt on that line is output without a trailing newline.
    removeEcho ls = case break (sentinelEchoPrefix `T.isInfixOf`) (reverse ls) of
      (_, []) -> filter (not . isSentinelLine) ls
      (_, echoLine : revBefore) ->
        let before = filter (not . isSentinelLine) (reverse revBefore)
            x0 = T.stripEnd (fst (T.breakOn sentinelEchoPrefix echoLine))
         in stripPrompt before x0 promptLs

-- | Remove the prompt that precedes the echoed sentinel. It is matched
-- against the prompt GHCi printed after the marker, with each run of digits
-- matching any run of digits (prompts often show a line number or the time).
-- A prompt can span several lines; the longest tail of 'cPrompt' that
-- matches is removed.
stripPrompt :: [Text] -> Text -> [Text] -> [Text]
stripPrompt before x0 promptLs =
  fromMaybe plain (listToMaybe [r | k <- [length promptLs, length promptLs - 1 .. 1], Just r <- [tryK k]])
  where
    plain = before ++ [x0 | not (T.null x0)]
    tryK k =
      let pk = map T.stripEnd (lastN k promptLs)
          (pInit, pLast) = (init pk, last pk)
          m = length pInit
       in case promptSuffixLength pLast x0 of
            Just len
              | length before >= m
              , and (zipWith matchesWhole pInit (lastN m before)) ->
                  let x = T.stripEnd (T.dropEnd len x0)
                   in Just (take (length before - m) before ++ [x | not (T.null x)])
            _ -> Nothing
    matchesWhole p l = promptSuffixLength p l == Just (T.length l)

-- | If @s@ ends with text matching prompt @p@, the length of that text. Each
-- run of digits in @p@ matches any non-empty run of digits.
promptSuffixLength :: Text -> Text -> Maybe Int
promptSuffixLength p s = go (T.reverse p) (T.reverse s) 0
  where
    go pr sr n = case T.uncons pr of
      Nothing -> Just n
      Just (c, pr')
        | isDigit c ->
            let (ds, sr') = T.span isDigit sr
             in if T.null ds then Nothing else go (T.dropWhile isDigit pr) sr' (n + T.length ds)
        | otherwise -> case T.uncons sr of
            Just (d, sr') | c == d -> go pr' sr' (n + 1)
            _ -> Nothing

-- | Output so far of a command that hasn't finished, with input echo and
-- sentinel lines removed.
partialOutput :: Int -> BS.ByteString -> [Text]
partialOutput echoed = filter (not . isSentinelLine) . drop echoed . clean

-- | The last (unterminated) line of terminal output: at an idle GHCi, its
-- prompt plus anything typed but not yet entered.
trailingLine :: BS.ByteString -> Text
trailingLine dat = case clean dat of
  [] -> ""
  ls -> last ls

------------------------------------------------------------------------------
-- Is GHCi at its prompt?

-- | How the last line of output compares with GHCi's prompt.
data PromptState
  = AtPrompt
  | TypedInput Text -- ^ the prompt, then text typed but not yet entered
  | NotAtPrompt
  deriving (Eq, Show)

-- | Compare the trailing line of output with a known prompt (both without
-- trailing whitespace). Runs of digits in the prompt match any digits, since
-- prompts often show a line number or the time.
promptState :: Text -> Text -> PromptState
promptState prompt line = case promptPrefixLength prompt line of
  Just n
    | n == T.length line -> AtPrompt
    | otherwise -> TypedInput (T.strip (T.drop n line))
  Nothing -> NotAtPrompt

-- | If @s@ starts with text matching prompt @p@, the length of that text.
promptPrefixLength :: Text -> Text -> Maybe Int
promptPrefixLength p0 s0 = go p0 s0 0
  where
    go p s n = case T.uncons p of
      Nothing -> Just n
      Just (c, p')
        | isDigit c ->
            let (ds, s') = T.span isDigit s
             in if T.null ds then Nothing else go (T.dropWhile isDigit p) s' (n + T.length ds)
        | otherwise -> case T.uncons s of
            Just (d, s') | c == d -> go p' s' (n + 1)
            _ -> Nothing

-- | Whether terminal echo is on, from the output of @stty -a@. GHCi's line
-- editor turns echo off while it waits at the prompt (it draws what you type
-- itself), and it is back on whenever anything else is running.
sttyEcho :: Text -> Maybe Bool
sttyEcho out
  | "-echo" `elem` ws = Just False
  | "echo" `elem` ws = Just True
  | otherwise = Nothing
  where
    ws = T.words out

------------------------------------------------------------------------------
-- Cleaning terminal output

-- | Decode UTF-8, replacing invalid bytes with U+FFFD.
decodeLenient :: BS.ByteString -> Text
decodeLenient = decodeUtf8With lenientDecode

-- | Turn raw terminal output into lines of plain text.
clean :: BS.ByteString -> [Text]
clean = map (renderLine . T.dropWhileEnd (== '\r')) . T.splitOn "\n" . stripAnsi . lineEdits . decodeLenient

-- | Line editors may redraw input with cursor movement rather than
-- backspaces (haskeline does under tmux 3.6). Turn @ESC [ n D@ (cursor left)
-- into @n@ backspaces and @ESC [ K@ (erase to the end of the line) into DEL,
-- which 'renderLine' applies.
lineEdits :: Text -> Text
lineEdits t = case T.breakOn "\ESC[" t of
  (pre, rest)
    | T.null rest -> pre
    | otherwise ->
        let body = T.drop 2 rest
            (digits, after) = T.span isDigit body
            count = if T.null digits then 1 else min 1000 (read (T.unpack (T.takeEnd 4 digits)))
         in case T.uncons after of
              Just ('D', r) -> pre <> T.replicate count "\b" <> lineEdits r
              Just ('K', r) | digits `elem` ["", "0"] -> pre <> "\DEL" <> lineEdits r
              _ -> pre <> "\ESC[" <> lineEdits body

-- | Remove terminal escape sequences (colours, cursor movement, titles) and
-- bell characters. NEL becomes a newline.
stripAnsi :: Text -> Text
stripAnsi = T.concat . go
  where
    go t =
      let (plain, rest) = T.break (\c -> c == '\ESC' || c == '\a') t
       in plain : case T.uncons rest of
            Nothing -> []
            Just ('\a', r) -> go r
            -- NEL (next line): haskeline ends echoed input with it under some
            -- terminals (e.g. tmux 3.6) instead of CR LF
            Just (_, r) | Just ('E', r') <- T.uncons r -> "\n" : go r'
            Just (_, r) -> go (skipEscape r)
    -- the text after an ESC, with the rest of the escape sequence removed
    skipEscape r = case T.uncons r of
      Just ('[', r') -> T.drop 1 (T.dropWhile (not . csiFinal) r') -- CSI
      Just (']', r') -> dropOsc r' -- OSC
      Just (c, r')
        | c == '(' || c == ')' -> T.drop 1 r' -- charset selection
        | (c >= '@' && c <= '_') || c == '=' || c == '>' -> r' -- 2-byte escapes
      _ -> r
    csiFinal c = c >= '@' && c <= '~'
    -- OSC ends with BEL or ESC \
    dropOsc r =
      let rest = T.dropWhile (\c -> c /= '\a' && c /= '\ESC') r
       in case T.uncons rest of
            Just ('\a', r') -> r'
            Just (_, r') -> case T.uncons r' of
              Just ('\\', r'') -> r''
              _ -> dropOsc r'
            Nothing -> T.empty

-- | Apply carriage returns, backspaces and DEL (erase to the end of the line,
-- from 'lineEdits') within one line the way a terminal would, and drop
-- trailing whitespace.
renderLine :: Text -> Text
renderLine l
  | not (T.any (\c -> c == '\r' || c == '\b' || c == '\DEL') l) = T.stripEnd l
  | otherwise = T.stripEnd (T.pack (toList (fst (T.foldl' step (Seq.empty, 0) l))))
  where
    step (buf, _) '\r' = (buf, 0)
    step (buf, p) '\DEL' = (Seq.take p buf, p)
    step (buf, p) '\b' = (buf, max 0 (p - 1))
    step (buf, p) c
      | p < Seq.length buf = (Seq.update p c buf, p + 1)
      | otherwise = (buf Seq.|> c, p + 1 :: Int)

------------------------------------------------------------------------------
-- Input

-- | Split input into /units/, each a list of lines GHCi reads as one input;
-- they are sent one after another. Tabs become spaces (a tab would trigger
-- completion).
--
-- GHCi commands (lines starting with @:@) and imports at column 0 are units
-- of their own, as is a block already wrapped in @:{@ / @:}@. The remaining
-- lines are split into /chunks/: a line at column 0 and the indented lines
-- after it. Chunks that look like expressions or binds (see 'chunkKind') are
-- units of their own; consecutive declaration chunks form one unit, so a
-- type signature stays with its equations. A unit of several lines is
-- wrapped in @:{@ / @:}@. Empty input gives @[]@.
prepareInput :: Text -> [[Text]]
prepareInput command = filter (not . null) (map finish (units ls))
  where
    ls = T.splitOn "\n" . T.replace "\t" "    " $ T.filter (/= '\r') command

    units [] = []
    units (l : rest)
      | isOpen l =
          let (body, after) = break isClose rest
           in Left (l : body ++ [":}"]) : units (drop 1 after)
      | standalone l =
          let (more, after) = span continues rest in Right (l : more) : units after
      | otherwise =
          let (more, after) = break startsUnit rest
           in map Right (splitDeclsAndExprs (l : more)) ++ units after

    finish (Left raw) = raw
    finish (Right xs) = case dropWhile blank (dropWhileEnd blank xs) of
      ys@(_ : _ : _) -> [":{"] ++ ys ++ [":}"]
      ys -> ys

    isOpen = (== ":{") . T.strip
    isClose = (== ":}") . T.strip
    standalone x = ":" `T.isPrefixOf` x || x == "import" || "import " `T.isPrefixOf` x
    startsUnit x = isOpen x || standalone x
    continues x = blank x || maybe False (isSpace . fst) (T.uncons x)
    blank = T.all isSpace

-- | A short label for a unit, shown before its output when a command is
-- sent as several units: its first line (inside @:{ :}@), with @...@ if
-- there is more.
unitLabel :: [Text] -> Text
unitLabel u = case filter (not . T.all isSpace) (filter (\l -> T.strip l `notElem` [":{", ":}"]) u) of
  [] -> T.empty
  [l] -> ">>> " <> T.strip l
  l : _ -> ">>> " <> T.strip l <> " ..."

-- | Add one unit's output to the output so far, after its label (if any)
-- and a blank line separating it from earlier units. Units with no output
-- are left out when labelled.
labelOutput :: Maybe Text -> [Text] -> [Text] -> [Text]
labelOutput Nothing acc out = acc ++ out
labelOutput (Just label) acc out = case trimBlankLines out of
  [] -> acc
  out' -> acc ++ ["" | not (null acc)] ++ [label] ++ out'

-- | What a chunk of code (a line at column 0 and its indented
-- continuation lines) is, judged by a rough look at its tokens.
data ChunkKind
  = Neutral -- ^ only comments, pragmas and blank lines
  | Standalone -- ^ an expression or a statement: sent on its own
  | Declaration -- ^ grouped with neighbouring declarations
  deriving (Eq, Show)

-- | Split a group of lines without GHCi commands or imports into units:
-- each expression or statement on its own, consecutive declarations
-- together. Comment-only chunks go with the chunk after them.
splitDeclsAndExprs :: [Text] -> [[Text]]
splitDeclsAndExprs ls
  | Standalone `notElem` map snd kinded = [ls]
  | otherwise = merge (attachNeutral kinded)
  where
    kinded = [(c, chunkKind (T.intercalate "\n" c)) | c <- chunks ls]

    attachNeutral ((c, Neutral) : (c', k) : rest) = attachNeutral ((c ++ c', k) : rest)
    attachNeutral [(c, k), (c', Neutral)] = [(c ++ c', k)]
    attachNeutral (x : rest) = x : attachNeutral rest
    attachNeutral [] = []

    merge ((c, Declaration) : (c', Declaration) : rest) = merge ((c ++ c', Declaration) : rest)
    merge ((c, _) : rest) = c : merge rest
    merge [] = []

-- | Split lines at each line that starts at column 0, except lines that
-- can only continue the line above (such as @| guard = ...@ or @, field@).
chunks :: [Text] -> [[Text]]
chunks = foldr add []
  where
    add l ((x : xs) : cs) | not (startsChunk x) = (l : x : xs) : cs
    add l cs = [l] : cs
    startsChunk x = case T.uncons x of
      Nothing -> False
      Just (c, _)
        | isSpace c -> False
        | c `elem` ("|,)]}" :: String) -> False
        | otherwise -> firstWord x `notElem` ["then", "else", "of", "in", "where"]

firstWord :: Text -> Text
firstWord = T.takeWhile (\c -> isAlphaNum c || c == '_' || c == '\'') . T.stripStart

-- | Classify a chunk of code. A chunk that starts with a declaration keyword,
-- or has @=@ or @::@ outside brackets (before any @do@, @let@, @where@, @of@
-- or lambda, after which they belong to something nested), is a
-- declaration; one with @<-@ there is a statement; anything else is an
-- expression. Chunks with Template Haskell splices or name quotes are taken
-- to be declarations, which leaves them grouped as before.
chunkKind :: Text -> ChunkKind
chunkKind code = case tokens code of
  [] -> Neutral
  toks@(t0 : _)
    | t0 `elem` declKeywords -> Declaration
    | "$" `T.isPrefixOf` t0 -> Declaration
    | "''" `elem` toks -> Declaration
    | otherwise -> scan (0 :: Int) toks
  where
    scan _ [] = Standalone
    scan d (t : ts)
      | t `elem` ["(", "[", "{"] = scan (d + 1) ts
      | t `elem` [")", "]", "}"] = scan (max 0 (d - 1)) ts
      | d > 0 = scan d ts
      | t `elem` ["=", "::"] = Declaration
      | t == "<-" = Standalone
      | t `elem` layoutStarts = Standalone
      | otherwise = scan d ts
    declKeywords =
      [ "data", "type", "newtype", "class", "instance", "deriving", "default"
      , "infix", "infixl", "infixr", "foreign", "pattern"
      ]
    layoutStarts = ["do", "mdo", "let", "where", "of", "\\", "rec"]

-- | A rough Haskell tokenizer: identifiers, operators and brackets, with
-- comments and string and character literals left out. A Template Haskell
-- name quote (@''T@) gives the token @''@.
tokens :: Text -> [Text]
tokens t = case T.uncons t of
  Nothing -> []
  Just (c, r)
    | "{-" `T.isPrefixOf` t -> tokens (skipBlockComment (1 :: Int) (T.drop 2 t))
    | c == '"' -> tokens (skipString r)
    | c == '\'' ->
        if "'" `T.isPrefixOf` r
          then "''" : tokens (T.drop 1 r)
          else tokens (skipChar r)
    | c `elem` ("([{}])" :: String) -> T.singleton c : tokens r
    | isIdentStart c ->
        let (w, rest) = T.span isIdent t in w : tokens rest
    | isSymbol' c ->
        let (op, rest) = T.span isSymbol' t
         in if T.length op >= 2 && T.all (== '-') op
              then tokens (T.dropWhile (/= '\n') rest)
              else op : tokens rest
    | otherwise -> tokens r
  where
    isIdentStart x = isAlpha x || x == '_'
    isIdent x = isAlphaNum x || x == '_' || x == '\''
    isSymbol' x = x `elem` ("!#$%&*+./<=>?@\\^|-~:" :: String)
    skipString s = case T.uncons (T.dropWhile (\x -> x /= '"' && x /= '\\' && x /= '\n') s) of
      Just ('\\', s') -> skipString (T.drop 1 s')
      Just (_, s') -> s'
      Nothing -> T.empty
    -- after an opening quote: a character literal such as 'a' or '\n', or
    -- a promoted constructor ('Just), whose name is then read as usual
    skipChar s = case T.unpack (T.take 3 s) of
      ['\\', _, _] -> T.drop 1 (T.dropWhile (/= '\'') (T.drop 2 s))
      [_, '\''] -> T.drop 2 s
      [_, '\'', _] -> T.drop 2 s
      _ -> s
    skipBlockComment depth s
      | T.null s = T.empty
      | "-}" `T.isPrefixOf` s = if depth <= 1 then T.drop 2 s else skipBlockComment (depth - 1) (T.drop 2 s)
      | "{-" `T.isPrefixOf` s = skipBlockComment (depth + 1) (T.drop 2 s)
      | otherwise = skipBlockComment depth (T.drop 1 s)

------------------------------------------------------------------------------
-- Long output

-- | Output longer than this is shortened.
maxLines, headLines, tailLines :: Int
maxLines = 400
headLines = 300
tailLines = 60

trimBlankLines :: [Text] -> [Text]
trimBlankLines = dropWhile T.null . dropWhileEnd T.null

-- | Join already-trimmed lines for the agent. More than 'maxLines' lines are
-- cut to the first 'headLines' and last 'tailLines', with a note saying the
-- full output is at the given path (the caller writes that file).
summarizeOutput :: FilePath -> [Text] -> Text
summarizeOutput savedTo ls
  | null ls = "(no output)"
  | n <= maxLines = T.intercalate "\n" ls
  | otherwise =
      T.intercalate "\n" $
        take headLines ls
          ++ [ ""
             , "... [" <> tshow (n - headLines - tailLines) <> " lines omitted; full output ("
                 <> tshow n <> " lines) saved to " <> T.pack savedTo <> "] ..."
             , ""
             ]
          ++ lastN tailLines ls
  where
    n = length ls

------------------------------------------------------------------------------
-- Workspace folders

-- | The local path a @file:@ URI (an MCP root) names, percent-decoded as
-- UTF-8. Gives 'Nothing' for other schemes and for files on other hosts.
fileUriPath :: Text -> Maybe FilePath
fileUriPath uri = do
  rest <- T.stripPrefix "file://" uri
  let (host, path) = T.breakOn "/" rest
  if (host == "" || host == "localhost") && not (T.null path)
    then Just (T.unpack (decodeLenient (BS.pack (percentDecode (BS.unpack (encodeUtf8 path))))))
    else Nothing
  where
    percentDecode (37 : a : b : xs)
      | isHex a && isHex b = fromIntegral (hexVal a * 16 + hexVal b) : percentDecode xs
    percentDecode (x : xs) = x : percentDecode xs
    percentDecode [] = []
    isHex = isHexDigit . toEnum . fromIntegral
    hexVal = digitToInt . toEnum . fromIntegral

------------------------------------------------------------------------------
-- Utilities

lastN :: Int -> [a] -> [a]
lastN k xs = drop (length xs - k) xs

tshow :: Show a => a -> Text
tshow = T.pack . show
