{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Driving a GHCi session that runs in tmux (started by @ghci-session@).
--
-- Input goes in with @tmux send-keys@. Output is read from the log written by
-- @tmux pipe-pane@, never from the screen, so scrollback limits can't cut it
-- off. Each command is followed by a sentinel line whose output marks where
-- the command's output ends (see "SharedGhci.Output"), so nothing depends on
-- GHCi's prompt.
module SharedGhci.Session
  ( GhciError (..)
  , Session
  , newSession
  , setRoots
  , sendCommand
  , waitCmd
  , interrupt
  , restart
  , status
  ) where

import Control.Concurrent (threadDelay)
import Control.Exception
import Control.Monad (unless, when)
import qualified Data.ByteString as BS
import Data.IORef
import Data.List (dropWhileEnd)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Data.Time (defaultTimeLocale, formatTime, getZonedTime)
import Data.Time.Clock.POSIX (getPOSIXTime)
import GHC.Clock (getMonotonicTime)
import GHC.IO.Handle.Lock (LockMode (..), hTryLock)
import SharedGhci.Output
import System.Directory
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, (</>))
import System.IO
import System.Process (getCurrentPid, readProcessWithExitCode)
import Text.Read (readMaybe)

newtype GhciError = GhciError Text
  deriving (Show)

instance Exception GhciError

throwG :: Text -> IO a
throwG = throwIO . GhciError

-- | Contents of @.shared-ghci/state@, written by @ghci-session start@. Paths
-- and tmux arguments are 'String' because that is what the process and
-- filepath APIs take.
data State = State
  { stSession :: String
  , stSocket :: String
  , stTmux :: FilePath
  , stLog :: FilePath
  , stDir :: FilePath
  , stCmd :: String
  , stStateDir :: FilePath
  }

-- | Something we typed and are waiting for: a command, or just a sentinel to
-- find out when GHCi is ready (a probe).
data Pending = Pending
  { pOffset :: !Integer -- ^ log size when it was sent
  , pSentinel :: !Integer -- ^ the sentinel whose marker ends it
  , pLines :: !Int -- ^ input lines typed before the sentinel
  , pProbe :: !Bool
  , pLog :: FilePath
  , pRest :: [[Text]] -- ^ input units still to send once this one finishes
  , pLabel :: Maybe Text
  -- ^ shown before this unit's output, when the command has several units
  }

data Session = Session
  { sPending :: IORef (Maybe Pending)
  , sPrompt :: IORef (Maybe Text)
  -- ^ last line of the prompt GHCi showed after our latest sentinel
  , sNextSentinel :: IORef Integer
  , sRoots :: IORef [FilePath]
  -- ^ the client's workspace folders (MCP roots), searched for the session
  }

-- | Sentinel numbers start from the current time, so markers left in the log
-- by an earlier server process can't be mistaken for ours.
newSession :: IO Session
newSession = do
  t <- getPOSIXTime
  Session <$> newIORef Nothing <*> newIORef Nothing <*> newIORef (floor (t * 1000) * 1000) <*> newIORef []

-- | Record the client's workspace folders.
setRoots :: Session -> [FilePath] -> IO ()
setRoots sess = writeIORef (sRoots sess)

pollMicros :: Int
pollMicros = 100000

------------------------------------------------------------------------------
-- State and tmux

stateDirName :: FilePath
stateDirName = ".shared-ghci"

-- | Find and read the session's state file. The search starts from
-- @SHARED_GHCI_DIR@ if it is set; otherwise from each of the client's
-- workspace folders, then the server's working directory. From each start
-- it goes upward through the parent directories.
loadState :: Session -> IO State
loadState sess = do
  env <- lookupEnv "SHARED_GHCI_DIR"
  roots <- readIORef (sRoots sess)
  cwd <- getCurrentDirectory
  starts <- mapM makeAbsolute $ case env of
    Just d | not (null d) -> [d]
    _ -> roots ++ [cwd]
  let walk d = do
        let f = d </> stateDirName </> "state"
        exists <- doesFileExist f
        if exists
          then pure (Just (d, f))
          else do
            let p = takeDirectory d
            if p == d then pure Nothing else walk p
      firstFound [] =
        throwG $
          "No shared GHCi session found for " <> T.intercalate ", " (map T.pack (dedupe starts))
            <> ". Ask the user to run `ghci-session start` (or "
            <> "`ghci-session start -- <repl command>`) in the project root."
      firstFound (d : ds) = maybe (firstFound ds) pure =<< walk d
      dedupe = foldr (\x acc -> x : filter (/= x) acc) []
  (dir, file) <- firstFound starts
  txt <- decodeLenient <$> BS.readFile file
  let kvs = [(k, T.drop 1 v) | l <- T.lines txt, let (k, v) = T.breakOn "=" l, not (T.null v)]
      get k = maybe "" T.unpack (lookup k kvs)
  pure
    State
      { stSession = get "session"
      , stSocket = get "socket"
      , stTmux = get "tmux"
      , stLog = get "log"
      , stDir = get "dir"
      , stCmd = get "cmd"
      , stStateDir = dir </> stateDirName
      }

tmux :: State -> [String] -> IO (ExitCode, String, String)
tmux st args = readProcessWithExitCode (stTmux st) (["-L", stSocket st] ++ args) ""

tmuxOk :: State -> [String] -> IO ()
tmuxOk st args = do
  (ec, _, err) <- tmux st args
  case ec of
    ExitSuccess -> pure ()
    _ -> throwG ("tmux " <> T.pack (unwords (take 1 args)) <> " failed: " <> T.strip (T.pack err))

-- | The active pane of the exactly-named session.
paneTarget :: State -> String
paneTarget st = "=" ++ stSession st ++ ":"

-- | Type lines into GHCi, each followed by Enter, in a single write. Sending
-- them together means they arrive while GHCi is reading input, so the
-- terminal doesn't echo the later lines into the middle of the output.
typeLines :: State -> [Text] -> IO ()
typeLines st ls =
  tmuxOk st ["send-keys", "-t", paneTarget st, "-l", "--", T.unpack (T.concat (map (<> "\r") ls))]

data PaneState = Running | Dead | Missing
  deriving (Eq)

paneState :: State -> IO PaneState
paneState st = do
  (ec, out, _) <- tmux st ["display-message", "-p", "-t", paneTarget st, "#{pane_dead}"]
  pure $ case ec of
    ExitSuccess | T.strip (T.pack out) == "1" -> Dead
    ExitSuccess -> Running
    _ -> Missing

requireRunning :: State -> IO ()
requireRunning st = do
  ps <- paneState st
  case ps of
    Running -> pure ()
    Missing ->
      throwG $
        "The GHCi tmux session '" <> T.pack (stSession st) <> "' is not running. Ask the "
          <> "user to run `ghci-session start` in the project root."
    Dead -> do
      t <- logTail st 40
      throwG $
        "GHCi has exited (it was quit, crashed, or failed to start). Last output:\n\n"
          <> t
          <> "\n\nFix any problem shown, then call ghci_restart."

------------------------------------------------------------------------------
-- Reading the log

logSize :: State -> IO Integer
logSize st = either (\(_ :: IOException) -> 0) id <$> try (getFileSize (stLog st))

readLog :: State -> Integer -> Maybe Integer -> IO BS.ByteString
readLog st start mend = withBinaryFile (stLog st) ReadMode $ \h -> do
  hSeek h AbsoluteSeek start
  case mend of
    Nothing -> BS.hGetContents h
    Just e -> BS.hGet h (fromIntegral (e - start))

logTailBytes :: State -> Integer -> IO BS.ByteString
logTailBytes st n = do
  size <- logSize st
  readLog st (max 0 (size - n)) (Just size)

-- | The last @n@ lines of the log as plain text, without sentinel lines.
logTail :: State -> Int -> IO Text
logTail st n = do
  dat <- logTailBytes st (64 * 1024)
  let ls = dropWhileEnd T.null (filter (not . isSentinelLine) (clean dat))
  pure (T.intercalate "\n" (lastN n ls))

-- | Whether the pane's terminal has echo on, if @stty@ can tell us. Off means
-- GHCi is waiting at its prompt; on means something else is running. (Behind
-- a wrapper such as @docker run -it@ the outer terminal is always raw, so
-- this reads as off and only the prompt check below applies.)
paneEcho :: State -> IO (Maybe Bool)
paneEcho st = do
  (ec, out, _) <- tmux st ["display-message", "-p", "-t", paneTarget st, "#{pane_tty}"]
  let tty = T.unpack (T.strip (T.pack out))
  if ec /= ExitSuccess || null tty
    then pure Nothing
    else firstJust [["-a", "-f", tty], ["-a", "-F", tty]] -- BSD/macOS, then GNU
  where
    firstJust [] = pure Nothing
    firstJust (args : rest) = do
      r <- try (readProcessWithExitCode "stty" args "")
      case r of
        Right (ExitSuccess, o, _) | Just e <- sttyEcho (T.pack o) -> pure (Just e)
        Right _ -> firstJust rest
        Left (_ :: IOException) -> pure Nothing

-- | Whether it is safe to type into GHCi.
data Readiness
  = Ready
  | OtherAgent Text -- ^ another shared-ghci server's command is running
  | Typed Text -- ^ someone has typed unsent input at the prompt
  | Busy -- ^ terminal echo is on: GHCi is running something
  | Unsure Text -- ^ the last line doesn't look like GHCi's prompt

readiness :: Session -> State -> IO Readiness
readiness sess st = do
  other <- otherAgent st
  e <- paneEcho st
  if
    | Just who <- other -> pure (OtherAgent who)
    | e == Just True -> pure Busy
    | otherwise -> do
        mp <- readIORef (sPrompt sess)
        t <- trailingLine <$> logTailBytes st 4096
        pure $ case mp of
          Just p | not (T.null p) -> case promptState p t of
            AtPrompt -> Ready
            TypedInput typed -> Typed typed
            NotAtPrompt -> Unsure t
          _ -> Ready -- prompt not learned yet

-- | Refuse to type unless GHCi is waiting at its prompt with nothing typed.
requireReady :: Session -> State -> IO ()
requireReady sess st = do
  r <- readiness sess st
  let advice =
        " Wait for the user to finish (ghci_wait waits until GHCi is back at its \
        \prompt), or ask them. Don't interrupt something the user is running \
        \without asking."
  case r of
    Ready -> pure ()
    OtherAgent who -> throwG (otherAgentMessage who)
    Typed typed -> throwG (typedMessage typed)
    Busy ->
      throwG $
        "GHCi is running something and isn't at its prompt (for example, the user \
        \may be running :main or a long evaluation)." <> advice
    Unsure t ->
      throwG $
        "GHCi doesn't appear to be at its prompt; the last line of output is \""
          <> T.takeEnd 200 t <> "\"." <> advice

otherAgentMessage :: Text -> Text
otherAgentMessage who =
  "Another agent (" <> who <> ") is running a command in this GHCi session. Wait \
  \for it to finish (ghci_wait waits until GHCi is free), or ask the user."

typedMessage :: Text -> Text
typedMessage typed =
  "Someone has typed unsent input at the GHCi prompt: \"" <> T.takeEnd 200 typed
    <> "\". Ask the user to finish or clear it; ghci_interrupt would discard it."

-- | Shorten output for the agent, saving the full text if it was cut.
formatOutput :: State -> [Text] -> IO Text
formatOutput st ls0 = do
  let ls = trimBlankLines ls0
      path = stStateDir st </> "last-output.txt"
  when (length ls > maxLines) $
    withFile path WriteMode $ \h -> hSetEncoding h utf8 >> TIO.hPutStr h (T.unlines ls)
  pure (summarizeOutput path ls)

------------------------------------------------------------------------------
-- Several servers on one session
--
-- Each agent runs its own server process, and two of them may use the same
-- session. Typing is done while holding an exclusive lock on
-- @.shared-ghci/lock@, and the server that typed last records its pending
-- sentinel in @.shared-ghci/owner@. Another server won't type until that
-- sentinel's marker is in the log (or the owner has exited, or GHCi was
-- restarted).

-- | Run an action holding the session's lock. It is only held while
-- checking readiness and typing, so waiting for it is brief.
withSessionLock :: State -> IO a -> IO a
withSessionLock st act =
  withBinaryFile (stStateDir st </> "lock") ReadWriteMode $ \h -> acquire h (50 :: Int) >> act
  where
    acquire h k = do
      got <- hTryLock h ExclusiveLock
      unless got $ do
        when (k <= 0) $ throwG "Timed out waiting for another shared-ghci server to finish typing into GHCi."
        threadDelay 100000
        acquire h (k - 1)

ownerFile :: State -> FilePath
ownerFile st = stStateDir st </> "owner"

-- | Record that this process is waiting for sentinel @n@, typed when the log
-- was @offset@ bytes long.
writeOwner :: State -> Integer -> Integer -> IO ()
writeOwner st offset n = do
  pid <- getCurrentPid
  let tmp = ownerFile st ++ ".tmp"
  writeFile tmp (unwords [show pid, show offset, show n] ++ "\n")
  renameFile tmp (ownerFile st)

clearOwner :: State -> IO ()
clearOwner st = void' (removeFile (ownerFile st))
  where
    void' a = either (\(_ :: IOException) -> ()) id <$> try a

-- | If another server process is waiting for a command it sent, a
-- description of it.
otherAgent :: State -> IO (Maybe Text)
otherAgent st = do
  me <- getCurrentPid
  r :: Either IOException BS.ByteString <- try (BS.readFile (ownerFile st))
  case map T.unpack . T.words . decodeLenient <$> r of
    Right [pidS, offS, nS]
      | pidS /= show me
      , Just (pid :: Integer) <- readMaybe pidS
      , Just off <- readMaybe offS
      , Just n <- readMaybe nS -> do
          alive <- processAlive pid
          size <- logSize st
          if not alive || size < off
            then pure Nothing
            else do
              dat <- readLog st off Nothing
              let done =
                    not (BS.null (snd (BS.breakSubstring (sentinelMarker n) dat)))
                      || not (BS.null (snd (BS.breakSubstring "===== shared-ghci: restarted" dat)))
              pure (if done then Nothing else Just ("shared-ghci server, pid " <> T.pack pidS))
    _ -> pure Nothing
  where
    processAlive pid = do
      res <- try (readProcessWithExitCode "kill" ["-0", show pid] "")
      pure $ case res of
        Right (ExitSuccess, _, _) -> True
        Right _ -> False
        Left (_ :: IOException) -> True

------------------------------------------------------------------------------
-- Commands

nextSentinel :: Session -> IO Integer
nextSentinel sess = atomicModifyIORef' (sNextSentinel sess) (\n -> (n + 1, n))

pendingFor :: Session -> State -> IO (Maybe Pending)
pendingFor sess st = do
  mp <- readIORef (sPending sess)
  pure $ case mp of
    Just p | pLog p == stLog st -> Just p
    _ -> Nothing

-- | Type @ls@ followed by a new sentinel, and record it as pending, with
-- the units to send after it. Call while holding the session lock.
startPending :: Session -> State -> [Text] -> Bool -> [[Text]] -> Maybe Text -> IO ()
startPending sess st ls probe rest label = do
  n <- nextSentinel sess
  size <- logSize st
  writeIORef (sPending sess) (Just (Pending size n (length ls) probe (stLog st) rest label))
  writeOwner st size n
  typeLines st (ls ++ [sentinelCommand n])

-- | Send GHCi input and wait up to @timeout@ seconds for its output.
sendCommand :: Session -> Text -> Double -> IO Text
sendCommand sess command timeout = do
  st <- loadState sess
  requireRunning st
  pend <- pendingFor sess st
  case pend of
    Just p
      | pProbe p -> throwG "GHCi isn't ready yet. Call ghci_wait until it is."
      | otherwise ->
          throwG
            "An earlier command is still running. Use ghci_wait to keep waiting \
            \for it, or ghci_interrupt to cancel it."
    Nothing -> pure ()
  (u0, rest0) <- case prepareInput command of
    [] -> throwG "empty command"
    u : us -> pure (u, us)
  deadline <- (+ timeout) <$> getMonotonicTime
  -- Each unit gets its own sentinel: GHCi echoes a line only when it reads
  -- it, so typing several units at once would interleave echoes and output.
  withSessionLock st $ do
    requireReady sess st
    startPending sess st u0 False rest0 (if null rest0 then Nothing else Just (unitLabel u0))
  snd <$> runUnits sess st timeout deadline []

-- | Wait for the pending command, then send the units after it one at a
-- time, until all have finished or @deadline@ passes. Returns whether
-- everything finished, and the output (of the whole run so far, given
-- earlier units' output @acc@).
runUnits :: Session -> State -> Double -> Double -> [Text] -> IO (Bool, Text)
runUnits sess st timeout deadline acc = do
  p <- maybe (throwG "nothing is pending") pure =<< readIORef (sPending sess)
  now <- getMonotonicTime
  r <- awaitPending sess st (max 0 (deadline - now))
  case r of
    Left partial -> do
      out <- formatOutput st (labelOutput (pLabel p) acc partial)
      let later = case length (pRest p) of
            0 -> ""
            k -> "; it also sends the " <> tshow k <> " later input(s) once this one finishes"
      pure
        ( False
        , out <> "\n\n[still running after " <> showSecs timeout
            <> "s: call ghci_wait to keep waiting, or ghci_interrupt to cancel" <> later <> "]"
        )
    Right out0 -> let out = labelOutput (pLabel p) acc out0 in case pRest p of
      [] -> (,) True <$> formatOutput st out
      u : rest -> do
        -- GHCi is back at its prompt; only another server can be in the way
        sent <- withSessionLock st $ do
          other <- otherAgent st
          case other of
            Just who -> pure (Left who)
            Nothing -> Right () <$ startPending sess st u False rest (unitLabel u <$ pLabel p)
        case sent of
          Right () -> runUnits sess st timeout deadline out
          Left who -> do
            o <- formatOutput st out
            pure
              ( True
              , o <> "\n\n[" <> tshow (length rest + 1) <> " later input(s) weren't sent: another agent ("
                  <> who <> ") started a command first. Send them again once it finishes.]"
              )

-- | Wait for the pending sentinel (and for a command, send its remaining
-- units). Returns whether everything finished, and the output.
waitPending :: Session -> State -> Double -> IO (Bool, Text)
waitPending sess st timeout = do
  p <- maybe (throwG "nothing is pending") pure =<< readIORef (sPending sess)
  if not (pProbe p)
    then do
      deadline <- (+ timeout) <$> getMonotonicTime
      runUnits sess st timeout deadline []
    else do
      r <- awaitPending sess st timeout
      case r of
        Right _ -> (,) True . ("GHCi is ready. Recent output:\n\n" <>) <$> logTail st 40
        Left _ -> do
          t <- logTail st 20
          pure
            ( False
            , "GHCi isn't ready after " <> showSecs timeout <> "s (still starting, "
                <> "or busy). Call ghci_wait again to keep waiting. Recent output:\n\n"
                <> t
            )

-- | Wait up to @timeout@ seconds for the pending sentinel. Gives the output
-- lines if it arrived (and clears the pending command), or else the output
-- so far.
awaitPending :: Session -> State -> Double -> IO (Either [Text] [Text])
awaitPending sess st timeout = do
  p <- maybe (throwG "nothing is pending") pure =<< readIORef (sPending sess)
  deadline <- (+ timeout) <$> getMonotonicTime
  let readSince = do
        size <- logSize st
        when (size < pOffset p) $ do
          writeIORef (sPending sess) Nothing
          throwG "The GHCi session was restarted while waiting."
        readLog st (pOffset p) Nothing
      loop = do
        dat <- readSince
        case findCompletion (pSentinel p) (pLines p) dat of
          Just _ -> do
            c <- awaitPrompt (10 :: Int)
            writeIORef (sPending sess) Nothing
            case filter (not . T.null) (cPrompt c) of
              [] -> pure ()
              ps -> writeIORef (sPrompt sess) (Just (last ps))
            pure (Right (cOutput c))
          Nothing -> do
            now <- getMonotonicTime
            if now >= deadline
              then pure (Left (partialOutput (pLines p) dat))
              else do
                ps <- paneState st
                when (ps /= Running) $ do
                  writeIORef (sPending sess) Nothing
                  requireRunning st
                threadDelay pollMicros
                loop
      -- GHCi prints its prompt just after the marker; give it a moment so we
      -- can learn the prompt (used to tidy output and spot unsent input).
      awaitPrompt tries = do
        dat <- readSince
        case findCompletion (pSentinel p) (pLines p) dat of
          Just c
            | tries <= 0 || any (not . T.null) (cPrompt c) -> pure c
          _ -> threadDelay 50000 >> awaitPrompt (tries - 1)
  loop

-- | Wait for a pending command, or else for GHCi to be ready for input: first
-- until it is back at its prompt (nothing is typed while something else is
-- running), then by sending a sentinel and waiting for it.
waitCmd :: Session -> Double -> IO Text
waitCmd sess timeout = do
  st <- loadState sess
  requireRunning st
  pend <- pendingFor sess st
  case pend of
    Just p | not (pProbe p) -> snd <$> waitPending sess st timeout
    _ -> do
      -- An earlier probe may have been swallowed by whatever was running;
      -- start afresh.
      writeIORef (sPending sess) Nothing
      deadline <- (+ timeout) <$> getMonotonicTime
      let loop = do
            r <- readiness sess st
            case r of
              Typed typed -> throwG (typedMessage typed)
              Busy -> keepWaiting "it's running something (perhaps started by the user), or still starting up"
              OtherAgent who -> keepWaiting ("another agent (" <> who <> ") is running a command")
              _ -> do
                -- At the prompt, or we can't tell (Unsure): a probe resyncs.
                now <- getMonotonicTime
                started <- withSessionLock st $ do
                  other <- otherAgent st
                  case other of
                    Just _ -> pure False
                    Nothing -> True <$ startPending sess st [] True [] Nothing
                if started
                  then snd <$> waitPending sess st (max 1 (deadline - now))
                  else loop
          keepWaiting why = do
            now <- getMonotonicTime
            if now >= deadline
              then do
                t <- logTail st 20
                pure $
                  "GHCi is still busy after " <> showSecs timeout <> "s: " <> why
                    <> ". Recent output:\n\n" <> t
              else requireRunning st >> threadDelay pollMicros >> loop
      loop

-- | Send Ctrl-C, then a new sentinel to find out when GHCi is back at its
-- prompt. GHCi occasionally misses a Ctrl-C (the terminal sees it, but the
-- evaluation carries on), so if the sentinel doesn't come back, try again.
interrupt :: Session -> IO Text
interrupt sess = do
  st <- loadState sess
  requireRunning st
  pend <- pendingFor sess st
  size <- logSize st
  -- Output since the original command (if any) is included in the result.
  let base = case pend of
        Just old -> old
        Nothing -> Pending size 0 0 False (stLog st) [] Nothing
      attempt :: Int -> IO Text
      attempt k = do
        tmuxOk st ["send-keys", "-t", paneTarget st, "C-c"]
        threadDelay 200000
        -- Ctrl-C discards input GHCi hasn't read yet, including any earlier
        -- sentinel, so type a new one.
        n <- nextSentinel sess
        -- units not yet sent are dropped
        writeIORef (sPending sess) (Just base {pSentinel = n, pRest = []})
        withSessionLock st $ do
          writeOwner st (pOffset base) n
          typeLines st [sentinelCommand n]
        (done, out) <- waitPending sess st (if k < 3 then 3 else 10)
        if done || k >= 3 then pure out else attempt (k + 1)
  attempt 1

restart :: Session -> Double -> IO Text
restart sess timeout = do
  st <- loadState sess
  ps <- paneState st
  when (ps == Missing) $ requireRunning st
  now <- getZonedTime
  withFile (stLog st) AppendMode $ \h ->
    hPutStr h $
      "\n===== shared-ghci: restarted by agent at "
        ++ formatTime defaultTimeLocale "%Y-%m-%d %H:%M:%S" now
        ++ " =====\n"
  writeIORef (sPending sess) Nothing
  writeIORef (sPrompt sess) Nothing
  clearOwner st
  -- tmux 3.8 closes a pane's pipe-pane when its process exits, so if it is
  -- closed, reopen it under a placeholder process before GHCi starts.
  -- (pipe-pane -o would close a pipe that is still open.)
  tmuxOk st ["respawn-pane", "-k", "-t", paneTarget st, "-c", stDir st, "sleep 86400"]
  (_, piped, _) <- tmux st ["display-message", "-p", "-t", paneTarget st, "#{pane_pipe}"]
  when (T.strip (T.pack piped) /= "1") $
    tmuxOk st ["pipe-pane", "-t", paneTarget st, "cat >> " ++ shellQuote (stLog st)]
  tmuxOk st ["respawn-pane", "-k", "-t", paneTarget st, "-c", stDir st, stCmd st]
  threadDelay 200000
  waitCmd sess timeout

status :: Session -> Int -> IO Text
status sess n = do
  st <- loadState sess
  ps <- paneState st
  stateLine <- case ps of
    Dead -> pure "GHCi has EXITED"
    Missing -> pure "tmux session not running"
    Running -> do
      pend <- pendingFor sess st
      case pend of
        Just p
          | pProbe p -> pure "starting up, or busy (ghci_wait to keep waiting)"
          | otherwise ->
              pure $
                "running a command sent by the agent (ghci_wait to collect it"
                  <> (if null (pRest p) then "" else "; " <> tshow (length (pRest p)) <> " more input(s) to send")
                  <> ")"
        Nothing -> do
          r <- readiness sess st
          known <- maybe False (not . T.null) <$> readIORef (sPrompt sess)
          pure $ case r of
            Typed typed -> "someone has typed unsent input at the prompt: \"" <> typed <> "\""
            Busy -> "busy: GHCi is running something and isn't at its prompt"
            OtherAgent who -> "busy: another agent (" <> who <> ") is running a command"
            Unsure _ -> "unknown: the last line doesn't look like GHCi's prompt (ghci_wait checks)"
            Ready
              | known -> "idle at the prompt"
              | otherwise -> "probably idle (prompt not seen yet; ghci_wait checks)"
  recent <- logTail st n
  pure $
    T.intercalate
      "\n"
      [ "session: " <> T.pack (stSession st) <> " (tmux -L " <> T.pack (stSocket st) <> ")"
      , "command: " <> T.pack (stCmd st)
      , "log:     " <> T.pack (stLog st)
      , "state:   " <> stateLine
      ]
      <> "\n\nRecent output:\n\n"
      <> recent

showSecs :: Double -> Text
showSecs d
  | d == fromIntegral r = T.pack (show r)
  | otherwise = T.pack (show d)
  where
    r = round d :: Integer

tshow :: Show a => a -> Text
tshow = T.pack . show

-- | Quote a string for sh.
shellQuote :: String -> String
shellQuote x = "'" ++ concatMap (\c -> if c == '\'' then "'\\''" else [c]) x ++ "'"
