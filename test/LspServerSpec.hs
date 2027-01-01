{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | A live smoke test for @marran lsp@: a real executable, real pipes, and
--   JSON-RPC frames.  It is skipped unless 'MARRAN_EXE' points at a built
--   executable (or @marran@ is on @PATH@), because building the server is
--   the caller's job:
--
--   > MARRAN_EXE=$(stack path --local-install-root)/bin/marran stack test
module LspServerSpec (lspServerSpec) where

import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, bracket, try)
import qualified Data.ByteString.Char8 as BS
import Data.Char (isDigit)
import Data.Maybe (isJust)
import qualified Data.Text as T
import GHC.Clock (getMonotonicTime)
import System.Directory (
    createDirectory, findExecutable, getTemporaryDirectory, removeDirectoryRecursive
  )
import System.Environment (lookupEnv)
import System.Exit (ExitCode(..))
import System.FilePath ((</>))
import System.IO (Handle, hClose, hFlush, hSetBinaryMode, hWaitForInput)
import System.Process (
    CreateProcess(..), StdStream(..), ProcessHandle, createProcess,
    getProcessExitCode, proc, terminateProcess
  )
import System.Random (randomRIO)
import Test.Hspec

import qualified Language.LSP.Protocol.Types as L

lspServerSpec :: Spec
lspServerSpec = describe "lsp server" $
  it "answers initialize and publishes diagnostics over stdio" $ do
    executable <- locateServer
    case executable of
      Nothing -> pendingWith "set MARRAN_EXE to a built marran to run the LSP smoke test"
      Just path -> smoke path

locateServer :: IO (Maybe FilePath)
locateServer = do
  fromEnv <- lookupEnv "MARRAN_EXE"
  case fromEnv of
    Just path -> pure (Just path)
    Nothing -> findExecutable "marran"

-- | The URI a client sends for a path on this platform.  A FilePath is not a
--   URI: on Windows `file://` and `D:\…` do not parse, and the server ignores
--   a document whose URI it cannot turn back into a path, so a hand-made
--   `file://` concatenation made this test look like a hanging server.
fileUri :: FilePath -> String
fileUri = T.unpack . L.getUri . L.filePathToUri

smoke :: FilePath -> IO ()
smoke executable = do
  tmp <- getTemporaryDirectory
  suffix <- randomRIO (100000 :: Int, 999999 :: Int)
  let dir = tmp </> ("marran-lsp-smoke-" ++ show suffix)
      file = dir </> "Smoke.marr"
      uri = fileUri file
      broken = concat
        [ "module Main\n"
        , "\n"
        , "funct make () : {} Int =\n"
        , "  1\n"
        , "\n"
        , "funct main () : {} () =\n"
        , "  make ()\n"
        ]
      valid = concat
        [ "module Main\n"
        , "\n"
        , "funct make () : {} Int =\n"
        , "  1\n"
        , "\n"
        , "funct main () : {} Int =\n"
        , "  make ()\n"
        ]
      typo = concat
        [ "module Main\n"
        , "\n"
        , "funct make () : {} Int =\n"
        , "  1\n"
        , "\n"
        , "funct main () : {} Int =\n"
        , "  mkae ()\n"
        ]
      unformatted = concat
        [ "module Main\n"
        , "\n"
        , "funct make () : {} Int\n"
        , "  = 1\n"
        , "\n"
        , "funct main () : {} Int =\n"
        , "  make ()\n"
        ]
      unparsable = concat
        [ "module Main\n"
        , "\n"
        , "funct main () : {} () =\n"
        , "  @\n"
        ]
  bracket (createDirectory dir >> pure dir) removeDirectoryRecursive $ \_ -> do
    writeFile file broken
    bracket (start executable dir) stop $ \(hin, hout, process) -> do
      send hin (initialize dir)
      initialized <- waitFor hout 40 isInitializeResponse
      initialized `shouldSatisfy` isJust

      send hin "{\"jsonrpc\":\"2.0\",\"method\":\"initialized\",\"params\":{}}"
      send hin (didOpen uri broken)
      diagnostics <- waitFor hout 120 (has "textDocument/publishDiagnostics" .&&. has "E0003")
      diagnostics `shouldSatisfy` isJust
      -- The editor paints the message itself; an escape would show as text.
      fmap (not . BS.elem '\ESC') diagnostics `shouldBe` Just True

      send hin (didChange uri valid)
      cleared <- waitFor hout 120 (has "textDocument/publishDiagnostics" .&&. has "\"diagnostics\":[]")
      cleared `shouldSatisfy` isJust

      send hin (hoverRequest uri 2 2 7)
      hover <- waitFor hout 60
        (has "\"id\":2" .&&. has "contents" .&&. has "```marr"
          .&&. has "Defined in" .&&. has "command:marr.openSource")
      hover `shouldSatisfy` isJust

      send hin (definitionRequest uri 3 6 3)
      definition <- waitFor hout 60 (has "\"id\":3" .&&. has "\"uri\"")
      definition `shouldSatisfy` isJust

      send hin (completionRequest uri 4 3 2)
      completion <- waitFor hout 60 (has "\"id\":4" .&&. has "\"label\"")
      completion `shouldSatisfy` isJust

      send hin (documentSymbolRequest uri 5)
      symbols <- waitFor hout 60 (has "\"id\":5" .&&. has "\"name\"")
      symbols `shouldSatisfy` isJust

      send hin (semanticTokensRequest uri 6)
      semanticTokens <- waitFor hout 60
        (has "\"id\":6"
          .&&. has "\"data\":["
          .&&. has "\"resultId\":\""
          .&&. \body -> not ("\"data\":[]" `BS.isInfixOf` body))
      semanticTokens `shouldSatisfy` isJust

      send hin (referencesRequest uri 7 6 2 True)
      references <- waitFor hout 60 (has "\"id\":7" .&&. has "\"uri\"")
      references `shouldSatisfy` isJust

      send hin (prepareRenameRequest uri 8 6 2)
      prepareRename <- waitFor hout 60 (has "\"id\":8" .&&. has "\"start\"")
      prepareRename `shouldSatisfy` isJust

      send hin (renameRequest uri 9 6 2 "build")
      rename <- waitFor hout 60
        (has "\"id\":9" .&&. has "\"changes\"" .&&. has "\"newText\":\"build\"")
      rename `shouldSatisfy` isJust

      -- The partial analysis kept from a failed check still answers a quick
      -- fix: the undefined name is one transposition away from `make`.
      send hin (didChange uri typo)
      typed <- waitFor hout 120
        (has "textDocument/publishDiagnostics" .&&. has "E0007")
      typed `shouldSatisfy` isJust

      send hin (codeActionRequest uri 10 (6, 2) (6, 6)
        "`mkae` is not in scope\nnote: did you mean `make`?")
      quickFix <- waitFor hout 60
        (has "\"id\":10" .&&. has "Change to `make`")
      quickFix `shouldSatisfy` isJust

      -- Formatting answers with the whole document in the canonical layout.
      -- Saving is the editor's business: `format on save` is its setting, and
      -- the server only answers the request.
      send hin (didChange uri unformatted)
      send hin (formattingRequest uri 12)
      formatted <- waitFor hout 120
        (has "\"id\":12"
          .&&. has "\"newText\":\"module Main\\n\\nfunct make () : {} Int = 1\\n\\nfunct main () : {} Int = make ()\"")
      formatted `shouldSatisfy` isJust

      -- A document that does not parse has no safe rewrite.
      send hin (didChange uri unparsable)
      send hin (formattingRequest uri 13)
      refused <- waitFor hout 120 (has "\"id\":13" .&&. has "\"result\":null")
      refused `shouldSatisfy` isJust

      send hin "{\"jsonrpc\":\"2.0\",\"id\":11,\"method\":\"shutdown\",\"params\":null}"
      _ <- waitFor hout 20 (has "\"id\":11")
      send hin "{\"jsonrpc\":\"2.0\",\"method\":\"exit\",\"params\":null}"
      exit <- waitForExit process 20
      exit `shouldBe` Just ExitSuccess

start :: FilePath -> FilePath -> IO (Handle, Handle, ProcessHandle)
start executable dir = do
  (input, output, _stderr, process) <- createProcess (proc executable ["lsp"])
    { cwd = Just dir
    , std_in = CreatePipe
    , std_out = CreatePipe
    , std_err = Inherit
    }
  case (input, output) of
    (Just hin, Just hout) -> do
      hSetBinaryMode hin True
      hSetBinaryMode hout True
      pure (hin, hout, process)
    _ -> do
      ignoreIO (terminateProcess process)
      fail "lsp server did not get both pipes"

stop :: (Handle, Handle, ProcessHandle) -> IO ()
stop (hin, hout, process) = do
  ignoreIO (hClose hin)
  ignoreIO (hClose hout)
  ignoreIO (terminateProcess process)
  ignoreIO (waitForExit process 5)
  pure ()

-- | Closing an already closed pipe is harmless for the test's purpose.
ignoreIO :: forall a. IO a -> IO ()
ignoreIO action = do
  _ <- try action :: IO (Either SomeException a)
  pure ()

-- ---------------------------------------------------------------------------
-- Framing

send :: Handle -> String -> IO ()
send handle body = do
  let payload = BS.pack body
      header = BS.pack ("Content-Length: " ++ show (BS.length payload) ++ "\r\n\r\n")
  BS.hPut handle header
  BS.hPut handle payload
  hFlush handle

-- | Read frames until one matches, or until the wall clock passes the
--   deadline.  The server also sends log messages, so skipping frames is
--   normal.
waitFor :: Handle -> Int -> (BS.ByteString -> Bool) -> IO (Maybe BS.ByteString)
waitFor handle seconds matches = do
  deadline <- deadlineIn seconds
  go deadline
  where
    go deadline = do
      now <- getMonotonicTime
      if now >= deadline
        then pure Nothing
        else do
          frame <- nextFrame handle (deadline - now)
          case frame of
            Just body | matches body -> pure (Just body)
            _ -> go deadline

-- | Wait for the server to leave.  Polling, for the same reason the frames
--   are polled.
waitForExit :: ProcessHandle -> Int -> IO (Maybe ExitCode)
waitForExit process seconds = do
  deadline <- deadlineIn seconds
  go deadline
  where
    go deadline = do
      code <- getProcessExitCode process
      case code of
        Just exitCode -> pure (Just exitCode)
        Nothing -> do
          now <- getMonotonicTime
          if now >= deadline
            then pure Nothing
            else threadDelay 10000 >> go deadline

deadlineIn :: Int -> IO Double
deadlineIn seconds = (+ fromIntegral seconds) <$> getMonotonicTime

-- | One frame, waiting no longer than @seconds@.  Every read here is a poll:
--   on Windows a read that blocks is a foreign call the runtime cannot
--   interrupt, so `timeout` around a blocking read never fires and a server
--   that said nothing hung the suite instead of failing it.
nextFrame :: Handle -> Double -> IO (Maybe BS.ByteString)
nextFrame handle seconds = do
  deadline <- (+ seconds) <$> getMonotonicTime
  header <- readHeader deadline
  case header of
    Nothing -> pure Nothing
    Just length' -> readBytes deadline length'
  where
    readHeader deadline = do
      header <- headerLength deadline 0
      case header of
        Nothing -> pure Nothing
        Just length' -> pure (Just length')

    headerLength deadline length' = do
      line <- readLine deadline
      case line of
        Nothing -> pure Nothing
        Just trimmed
          | BS.null trimmed ->
              if length' == 0
                then headerLength deadline 0
                else pure (Just length')
          | otherwise -> headerLength deadline (maybe length' id (parseLength trimmed))

    readLine deadline = go []
      where
        go acc = do
          byte <- nextByte deadline
          case byte of
            Nothing -> pure Nothing
            Just byte'
              | byte' == '\n' -> pure (Just (stripCR (BS.pack (reverse acc))))
              | otherwise -> go (byte' : acc)

    readBytes deadline count = go count []
      where
        go 0 acc = pure (Just (BS.pack (reverse acc)))
        go remaining acc = do
          byte <- nextByte deadline
          case byte of
            Nothing -> pure Nothing
            Just byte' -> go (remaining - 1) (byte' : acc)

    nextByte deadline = do
      now <- getMonotonicTime
      if now >= deadline
        then pure Nothing
        else do
          ready <- hWaitForInput handle 0
          if ready
            then do
              byte <- BS.hGet handle 1
              pure (if BS.null byte then Nothing else Just (BS.head byte))
            else threadDelay 5000 >> nextByte deadline

parseLength :: BS.ByteString -> Maybe Int
parseLength line
  | "Content-Length:" `BS.isPrefixOf` line =
      case BS.dropWhile (not . isDigit) line of
        digits | BS.null digits -> Nothing
               | otherwise -> case BS.readInt digits of
                   Just (n, _) -> Just n
                   Nothing -> Nothing
  | otherwise = Nothing

stripCR :: BS.ByteString -> BS.ByteString
stripCR = BS.dropWhileEnd (== '\r')

-- ---------------------------------------------------------------------------
-- Messages

initialize :: FilePath -> String
initialize dir = concat
  [ "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\",\"params\":{"
  , "\"processId\":null,\"rootUri\":\"", escape (fileUri dir), "\",\"capabilities\":{}}}"
  ]

didOpen :: String -> String -> String
didOpen uri source = concat
  [ "{\"jsonrpc\":\"2.0\",\"method\":\"textDocument/didOpen\",\"params\":{"
  , "\"textDocument\":{\"uri\":\"", escape uri, "\",\"languageId\":\"marr\","
  , "\"version\":1,\"text\":\"", escape source, "\"}}}"
  ]

didChange :: String -> String -> String
didChange uri source = concat
  [ "{\"jsonrpc\":\"2.0\",\"method\":\"textDocument/didChange\",\"params\":{\"textDocument\":{\"uri\":\"", escape uri, "\",\"version\":2},\"contentChanges\":[{\"text\":\"", escape source, "\"}]}}"
  ]

hoverRequest :: String -> Int -> Int -> Int -> String
hoverRequest uri ident line character = concat
  [ "{\"jsonrpc\":\"2.0\",\"id\":", show ident, ",\"method\":\"textDocument/hover\",\"params\":{"
  , "\"textDocument\":{\"uri\":\"", escape uri, "\"},"
  , "\"position\":{\"line\":", show line, ",\"character\":", show character, "}}}"
  ]

definitionRequest :: String -> Int -> Int -> Int -> String
definitionRequest uri ident line character = concat
  [ "{\"jsonrpc\":\"2.0\",\"id\":", show ident, ",\"method\":\"textDocument/definition\",\"params\":{"
  , "\"textDocument\":{\"uri\":\"", escape uri, "\"},"
  , "\"position\":{\"line\":", show line, ",\"character\":", show character, "}}}"
  ]

completionRequest :: String -> Int -> Int -> Int -> String
completionRequest uri ident line character = concat
  [ "{\"jsonrpc\":\"2.0\",\"id\":", show ident, ",\"method\":\"textDocument/completion\",\"params\":{"
  , "\"textDocument\":{\"uri\":\"", escape uri, "\"},"
  , "\"position\":{\"line\":", show line, ",\"character\":", show character, "}}}"
  ]

documentSymbolRequest :: String -> Int -> String
documentSymbolRequest uri ident = concat
  [ "{\"jsonrpc\":\"2.0\",\"id\":", show ident, ",\"method\":\"textDocument/documentSymbol\",\"params\":{"
  , "\"textDocument\":{\"uri\":\"", escape uri, "\"}}}"
  ]

semanticTokensRequest :: String -> Int -> String
semanticTokensRequest uri ident = concat
  [ "{\"jsonrpc\":\"2.0\",\"id\":", show ident, ",\"method\":\"textDocument/semanticTokens/full\",\"params\":{"
  , "\"textDocument\":{\"uri\":\"", escape uri, "\"}}}"
  ]

referencesRequest :: String -> Int -> Int -> Int -> Bool -> String
referencesRequest uri ident line character includeDeclaration = concat
  [ "{\"jsonrpc\":\"2.0\",\"id\":", show ident, ",\"method\":\"textDocument/references\",\"params\":{"
  , "\"textDocument\":{\"uri\":\"", escape uri, "\"},"
  , "\"position\":{\"line\":", show line, ",\"character\":", show character, "},"
  , "\"context\":{\"includeDeclaration\":", if includeDeclaration then "true" else "false", "}}}"
  ]

prepareRenameRequest :: String -> Int -> Int -> Int -> String
prepareRenameRequest uri ident line character = concat
  [ "{\"jsonrpc\":\"2.0\",\"id\":", show ident, ",\"method\":\"textDocument/prepareRename\",\"params\":{"
  , "\"textDocument\":{\"uri\":\"", escape uri, "\"},"
  , "\"position\":{\"line\":", show line, ",\"character\":", show character, "}}}"
  ]

renameRequest :: String -> Int -> Int -> Int -> String -> String
renameRequest uri ident line character newName = concat
  [ "{\"jsonrpc\":\"2.0\",\"id\":", show ident, ",\"method\":\"textDocument/rename\",\"params\":{"
  , "\"textDocument\":{\"uri\":\"", escape uri, "\"},"
  , "\"position\":{\"line\":", show line, ",\"character\":", show character, "},"
  , "\"newName\":\"", escape newName, "\"}}"
  ]

formattingRequest :: String -> Int -> String
formattingRequest uri ident = concat
  [ "{\"jsonrpc\":\"2.0\",\"id\":", show ident, ",\"method\":\"textDocument/formatting\",\"params\":{"
  , "\"textDocument\":{\"uri\":\"", escape uri, "\"},"
  , "\"options\":{\"tabSize\":2,\"insertSpaces\":true}}}"
  ]

codeActionRequest
  :: String -> Int -> (Int, Int) -> (Int, Int) -> String -> String
codeActionRequest uri ident (line, character) (endLine, endCharacter) message = concat
  [ "{\"jsonrpc\":\"2.0\",\"id\":", show ident, ",\"method\":\"textDocument/codeAction\",\"params\":{"
  , "\"textDocument\":{\"uri\":\"", escape uri, "\"},"
  , "\"range\":{\"start\":{\"line\":", show line, ",\"character\":", show character, "},"
  , "\"end\":{\"line\":", show endLine, ",\"character\":", show endCharacter, "}},"
  , "\"context\":{\"diagnostics\":[{"
  , "\"range\":{\"start\":{\"line\":", show line, ",\"character\":", show character, "},"
  , "\"end\":{\"line\":", show endLine, ",\"character\":", show endCharacter, "}},"
  , "\"severity\":1,\"code\":\"E0007\",\"source\":\"marran\","
  , "\"message\":\"", escape message, "\"}]}}}"
  ]

escape :: String -> String
escape = concatMap escapeChar
  where
    escapeChar '\n' = "\\n"
    escapeChar '\r' = "\\r"
    escapeChar '\t' = "\\t"
    escapeChar '"' = "\\\""
    escapeChar '\\' = "\\\\"
    escapeChar c = [c]

-- ---------------------------------------------------------------------------
-- Predicates

isInitializeResponse :: BS.ByteString -> Bool
isInitializeResponse body = has "\"id\":1" body && has "capabilities" body

has :: BS.ByteString -> BS.ByteString -> Bool
has needle haystack = needle `BS.isInfixOf` haystack

(.&&.) :: (a -> Bool) -> (a -> Bool) -> a -> Bool
(f .&&. g) value = f value && g value
