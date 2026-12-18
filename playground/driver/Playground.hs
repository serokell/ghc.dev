-- The driver: GHC, compiled to WebAssembly, as a library the playground's
-- worker calls through JSFFI. It keeps one GHC session alive across calls.
--
-- The worker writes the modules into the in-memory file system, under
-- /tmp/work, before it calls ghcLoad; the inputs of ghcRun and ghcGhci go
-- to /tmp/run: stdin, args and env (withInputs). /tmp/run/stdout and /tmp/run/stderr are devices that pass
-- the program's output on to the worker as it is written (boot-core.mjs),
-- so it isn't in the results. Results are JSON, in the shapes of
-- frontend/src/lib/compiler.ts.
--
-- It builds with GHC 10.0, 9.14 and 9.12; CPP covers where their APIs differ.

{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE PatternSynonyms #-}

module Playground () where

import Control.Concurrent (ThreadId, myThreadId)
import Control.Concurrent.MVar
import Control.Exception
import Control.Monad
import Control.Monad.IO.Class
import Data.Char (isAlphaNum, isSpace, isUpper, ord)
import Data.Containers.ListUtils (nubOrd)
import Data.Either (partitionEithers)
import Data.Data (Data, cast, gmapQ, gmapQi, tyConName, typeOf, typeRepTyCon)
import Data.Foldable (toList)
import Data.Function (on)
import Data.IORef
import Data.List (dropWhileEnd, intersperse, isPrefixOf, partition, sortBy, sortOn, stripPrefix, (\\))
import Data.Maybe (catMaybes, fromMaybe, isJust, listToMaybe)
import GHC.Clock (getMonotonicTime)
import Numeric (showFFloat)
import System.Directory (createDirectoryIfMissing, setCurrentDirectory)
import System.Environment (withArgs, withProgName)
import qualified System.Environment.Blank as Blank
import System.Exit (ExitCode (..))
import System.IO
import System.IO.Unsafe (unsafePerformIO)
import GHC.IO.Handle.Types (Handle (..))
import GHC.Wasm.Prim (JSString (..), fromJSString, toJSString)

import GHC
import GHC.Driver.Config.Parser (initParserOpts)
import GHC.Data.StringBuffer (StringBuffer, stringToStringBuffer)
import GHC.Driver.Main (hscParseModuleWithLocation)
import GHC.Parser (parseHeader)
import qualified GHC.Parser as Parser
import GHC.Parser.Header (getOptions, toArgs)
#if __GLASGOW_HASKELL__ >= 914
import GHC.Driver.Session (dopt, gopt_set, parseDynamicFilePragma, supportedLanguagesAndExtensions, xopt_unset)
import GHC.Platform (platformArchOS)
import GHC.Types.Basic (convImportLevel)
#else
import GHC.Driver.Session (dopt, gopt_set, parseDynamicFilePragma, xopt_unset)
#endif
import GHC.Driver.Session (FlagSpec (..), allNonDeprecatedFlags, defaultDynFlags, fFlags, flagSuggestions, lang_set, packageFlagsChanged, settings, wWarningFlags, wopt, xFlags, xopt)
import GHC.Driver.Config.Diagnostic (initDiagOpts, initPrintConfig)
import GHC.Driver.Errors (printOrThrowDiagnostics)
import GHC.Driver.Errors.Types (GhcMessage (GhcDriverMessage))
import GHC.Types.Name.Occurrence (isDataOcc, isTcOcc, occNameString)
import GHC.Types.Name.Reader (rdrNameOcc)
import GHC.Unit.State (listVisibleModuleNames)
import GHC.Parser.Lexer (ParseResult (..), initParserState, unP)
import GHC.Types.SrcLoc (mkRealSrcLoc)
import GHC.Driver.Flags (DumpFlag (..), defaultLanguage)
import qualified GHC.Data.EnumSet as EnumSet
import GHC.Core.TyCo.Ppr (pprSigmaType)
import GHC.Data.FastString (mkFastString, unpackFS)
import GHC.Driver.Env (HscEnv (..), hsc_units)
import GHC.Driver.Monad (Session (..), modifySession, reflectGhc, reifyGhc)
import GHC.Runtime.Context (emptyInteractiveContext, icInteractiveModule, setInteractivePrintName)
import GHC.Types.Error (DiagnosticCode (..), MessageClass (..))
import GHC.Iface.Type (AltPpr (..), ShowForAllFlag (..), ShowHowMuch (..), ShowSub (..))
import GHC.Types.Name (getOccString, isSymOcc, pprInfixName)
import GHC.Types.Name.Occurrence (elemOccSet, mkOccSet)
import GHC.Types.Name.Set (elemNameSet, mkNameSet)
import GHC.Types.TyThing (tyThingParent_maybe)
import GHC.Types.TyThing.Ppr (pprTyThing, pprTyThingInContextLoc)
import GHC.Utils.Logger
import GHC.Driver.Ppr (showSDocForUser)
import qualified Data.Map as M
import GHC.Driver.Plugins (Plugin (..), PluginWithArgs (..), Plugins (..), StaticPlugin (..), defaultPlugin, purePlugin)
import GHC.Iface.Ext.Ast (enrichHie)
import GHC.Iface.Ext.Types (ContextInfo (..), HieAST (..), HieASTs (..), IdentifierDetails (..), NodeInfo (..), NodeOrigin (..), SourcedNodeInfo (..), pattern HiePath)
import GHC.Tc.Module (getRenamedStuff)
import GHC.Tc.Types (TcGblEnv (..))
import qualified GHC.Tc.Utils.Monad as Tc
import Control.Applicative ((<|>))
import GHC.Core.ConLike (ConLike (..))
import qualified GHC.LanguageExtensions as LangExt
#if __GLASGOW_HASKELL__ >= 1000
import GHC.Types.SourceError (initSourceErrorContext)
#else
import GHC.Core.DataCon (dataConDisplayType)
#endif
import GHC.Driver.Env (lookupType)
import GHC.Types.Name (nameModule_maybe, nameUnique, wiredInNameTyThing_maybe)
import GHC.Types.Name.Env (lookupNameEnv, mkNameEnv)
import GHC.Types.TypeEnv (lookupTypeEnv)
import GHC.Utils.Outputable (SDoc, renderWithContext, ppr, (<+>), ($$), text, dcolon, empty, nest, neverQualify, vcat)

foreign export javascript "ghcInit" ghcInit :: JSString -> IO ()
foreign export javascript "ghcLoad" ghcLoad :: JSString -> JSString -> IO JSString
foreign export javascript "ghcRun" ghcRun :: IO JSString
foreign export javascript "ghcGhci" ghcGhci :: JSString -> IO JSString
foreign export javascript "ghcReset" ghcReset :: IO ()
foreign export javascript "ghcHeader" ghcHeader :: JSString -> IO JSString
foreign export javascript "ghcHighlight" ghcHighlight :: JSString -> IO JSString
foreign export javascript "ghcFlagStates" ghcFlagStates :: JSString -> JSString -> IO JSString
foreign export javascript "ghcFlags" ghcFlags :: IO JSString
foreign export javascript "ghcInterrupt" ghcInterrupt :: IO ()

workDir, runDir :: FilePath
workDir = "/tmp/work"
runDir = "/tmp/run"

----------------------------------------------------------------------
-- The session

data State = State
  { stSession :: Session
  -- The GHCi context of the last successful load.
  , stContext :: [InteractiveImport]
  }

{-# NOINLINE state #-}
state :: MVar (Maybe State)
state = unsafePerformIO (newMVar Nothing)

-- What the logger saw during the current command.
data Capture = Capture
  { capMessages :: Maybe Handle
  , capDiagnostics :: [Diagnostic]   -- newest first
  -- By flag and dump prefix (the module's source path without its
  -- extension, and a dot: A/B.), newest first; with KeepDumps.
  , capDumps :: [(DumpFlag, FilePath, String)]
  , capDumping :: Dumps
  }

-- What becomes of the dumps that GHC makes during a command.
data Dumps
  -- Kept by flag and module, for the Dumps tab (a load's).
  = KeepDumps
  -- Printed with the messages, where GHC makes them, as GHCi prints them
  -- (a notebook line's, with :set -ddump-ds).
  | PrintDumps

{-# NOINLINE capture #-}
capture :: IORef Capture
capture = unsafePerformIO (newIORef (Capture Nothing [] [] KeepDumps))

ghcInit :: JSString -> IO ()
ghcInit libdirJS = modifyMVar_ state $ \_ -> do
  let libdir = fromJSString libdirJS
  createDirectoryIfMissing True workDir
  createDirectoryIfMissing True runDir
  setCurrentDirectory workDir
  ref <- newIORef (error "ghcInit: no session")
  let session = Session ref
  flip reflectGhc session $ do
    initGhcMonad (Just libdir)
    logger <- getLogger
    dflags0 <- getSessionDynFlags
    (dflags1, _, _) <- parseDynamicFlags logger dflags0 $ map noLoc $
      [ "-package-env", "-"
      -- Progress lines: [1 of 2] Compiling …
      , "-v1"
      , "-fdiagnostics-color=never"
      , "-fno-break-points"
      -- Every load compiles every module, so that every module has dumps.
      , "-fforce-recomp"
      ]
    _ <- setSessionDynFlags dflags1
#if __GLASGOW_HASKELL__ >= 1000
      { backend = bytecodeBackend
#else
      { backend = interpreterBackend
#endif
      , ghcLink = LinkInMemory
      , importPaths = ["."]
      }
    modifyLogger (pushDumpHook dumpHook . pushLogHook (const logHook))
    modifySession $ \env -> env
      { hsc_plugins = (hsc_plugins env)
          { staticPlugins = [StaticPlugin (PluginWithArgs identsPlugin []) False] }
      }
  pure (Just (State session []))

-- Run a command in the session, one at a time.
withState :: (State -> IO (a, State)) -> IO a
withState f = modifyMVar state $ \case
  Nothing -> throwIO (ErrorCall "ghcInit has not been called")
  Just st -> do
    (a, st') <- f st
    pure (Just st', a)

inSession :: State -> Ghc a -> IO a
inSession st m = reflectGhc m (stSession st)

----------------------------------------------------------------------
-- Capturing GHC's output

logHook :: LogAction
logHook flags cls srcSpan doc = do
  cap <- readIORef capture
  forM_ (capMessages cap) $ \h ->
#if __GLASGOW_HASKELL__ >= 914
    defaultLogActionWithHandles h h flags cls srcSpan doc
#else
    -- 9.12's default log action writes to stdout and stderr only, so they
    -- point at h meanwhile.
    swapping stdout h $ swapping stderr h $
      defaultLogAction flags cls srcSpan doc `finally` (hFlush stdout >> hFlush stderr)
#endif
  case (cls, srcSpan) of
    (MCDiagnostic sev _ code, RealSrcSpan s _)
      | Just severity <- severityName sev ->
          modifyIORef' capture $ \c -> c
            { capDiagnostics = Diagnostic
                { dFile = unpackFS (srcSpanFile s)
                , dStart = (srcSpanStartLine s, srcSpanStartCol s)
                , dEnd = (srcSpanEndLine s, srcSpanEndCol s)
                , dSeverity = severity
                , dCode = toInteger . diagnosticCodeNumber <$> code
                , dMessage = renderWithContext (log_default_user_context flags) doc
                } : capDiagnostics c
            }
    _ -> pure ()
  where
    severityName = \case
      SevError -> Just "error"
      SevWarning -> Just "warning"
      SevIgnore -> Nothing

-- The dump action it replaces is GHC's own, which prints the dump with
-- the messages, through logHook.
dumpHook :: DumpAction -> DumpAction
dumpHook printDump flags style flag title format doc = do
  cap <- readIORef capture
  case capDumping cap of
    PrintDumps -> printDump flags style flag title format doc
    KeepDumps -> modifyIORef' capture $ \c -> c { capDumps = (flag, log_dump_prefix flags, rendered) : capDumps c }
  where
    -- A trace is many dumps without a title, a line or a few each.
    rendered =
      (if null title then "" else "==================== " ++ title ++ " ====================\n")
        ++ renderWithContext (log_default_dump_context flags) doc

-- Run an action, capturing what GHC logs. Returns GHC's printed output too.
capturing :: Dumps -> IO a -> IO (a, String, Capture)
capturing dumping act = do
  let path = runDir ++ "/messages"
  h <- openFile path WriteMode
  hSetEncoding h utf8
  writeIORef capture (Capture (Just h) [] [] dumping)
  a <- act `finally` hClose h
  cap <- readIORef capture
  writeIORef capture (Capture Nothing [] [] KeepDumps)
  messages <- readFileStrict path
  pure (a, messages, cap)

readFileStrict :: FilePath -> IO String
readFileStrict path = withFile path ReadMode $ \h -> do
  hSetEncoding h utf8
  s <- hGetContents h
  length s `seq` pure s

----------------------------------------------------------------------
-- load

data Diagnostic = Diagnostic
  { dFile :: String
  , dStart :: (Int, Int)
  , dEnd :: (Int, Int)
  , dSeverity :: String
  , dCode :: Maybe Integer
  , dMessage :: String
  }

-- The first argument lists the files under /tmp/work, one per line. The
-- second, flags for this load only, one per line (-ddump-tc-ast,
-- -dsuppress-uniques, …): the result has the dumps of each -ddump flag
-- there, by flag.
ghcLoad :: JSString -> JSString -> IO JSString
ghcLoad filesJS flagsJS = fmap (toJSString . render) $ withState $ \st -> do
  let files = filter (not . null) (lines (fromJSString filesJS))
      extra = filter (not . null) (lines (fromJSString flagsJS))
      -- GHC finds a .hs-boot file next to its module.
      sources = filter (not . (".hs-boot" `isSuffixOf'`)) files
  writeIORef identsFound []
  ((owner, (ok, hasMain, context, completions)), messages, cap) <- capturing KeepDumps $ inSession st $ do
    resetInteractive
    (ok, owner) <- withFlags extra $ handleSourceError (\e -> printException e >> pure Failed) $ do
      -- A file whose path spells a module's name (Data/Shape.hs) is a
      -- target by that name, and GHC finds it by searching, as in a Cabal
      -- package: so it reports a file that holds another module (GHC-28623).
      -- Any other file (main.hs, scratch.hs) is a target by its path, and
      -- may hold any module, as with `ghc main.hs`.
      targets <- forM sources $ \f -> do
        target <- guessTarget f Nothing Nothing
        pure $ case pathModule f of
          Just m -> target { targetId = TargetModule (mkModuleName m) }
          Nothing -> target
      setTargets targets
      load LoadAllTargets
    (,) owner <$> case ok of
      Failed -> pure (False, False, [], JNull)
      Succeeded -> do
        loaded <- map ms_mod . mgModSummaries <$> getModuleGraph
        let isMain m = moduleNameString (moduleName m) == "Main"
            context = case filter isMain loaded of
              mainMod : _ -> [iiModule mainMod]
              [] -> map iiModule loaded
        hasMain <- case filter isMain loaded of
          mainMod : _ -> do
            info <- getModuleInfo mainMod
            pure (maybe False (any ((== "main") . getOccString) . modInfoExports) info)
          [] -> pure False
        let context' = context ++ [IIDecl (simpleImportDecl (mkModuleName "Prelude"))]
        setContext context'
        names <- namesInScope
        liftIO (writeIORef namesSent names)
        completions <- completionsJSON names (map moduleName loaded)
        pure (True, hasMain, context', completions)
  found <- readIORef identsFound
  writeIORef identsFound []
  let st' = if ok then st { stContext = context } else st
      result = JObject
        [ ("ok", JBool ok)
        , ("messages", JString messages)
        , ("diagnostics", JArray (map diagnosticJSON (reverse (capDiagnostics cap))))
        , ("dumps", JObject
            [ (file, JObject
                [ (flag, JString (joinDumps ds))
                | flag <- extra
                , let ds = [d | (f, p, d) <- reverse (capDumps cap), owner f == Just flag, fileOf sources p == file]
                , not (null ds)
                ])
            | file <- nubOrd [fileOf sources p | (_, p, _) <- reverse (capDumps cap)]
            ])
        , ("hasMain", JBool hasMain)
        , ("idents", JObject [(file, JArray js) | (file, js) <- found])
        , ("completions", completions)
        ]
  pure (result, st')
  where
    isSuffixOf' suffix s = reverse suffix `isPrefixOf` reverse s
    joinDumps = foldr1 (\a b -> a ++ "\n" ++ b)
    -- The file that GHC made a dump of, from the dump's prefix: a module's
    -- and its .hs-boot file's are the same, and the module's is the one
    -- named. A prefix that is no file's is kept as it is.
    fileOf sources prefix =
      let base = fromMaybe prefix (stripPrefix "./" prefix)
      in fromMaybe base (listToMaybe [f | f <- sources, f == base ++ "hs"])

-- The module a Haskell file's path spells ("Data/Shape.hs" -> "Data.Shape"),
-- if it spells one ("data/shape.hs" doesn't). As moduleName in
-- frontend/src/lib/compiler.ts has it, and with GHC's own test of a
-- module name's components (looksLikeModuleName).
pathModule :: FilePath -> Maybe String
pathModule path = do
  stem <- reverse <$> stripPrefix (reverse ".hs") (reverse path)
  let parts = components stem
  guard (all conId parts)
  pure (concat (intersperse "." parts))
  where
    components s = case break (== '/') s of
      (part, _ : rest) -> part : components rest
      (part, []) -> [part]
    conId (c : cs) = isUpper c && all (\x -> isAlphaNum x || x == '_' || x == '\'') cs
    conId [] = False

-- What the notebook completes, as GHCi's Tab does (ghciCompleteWord in
-- ghc/GHCi/UI.hs): the names in scope after the load; and the modules that
-- can be imported, the loaded ones first. The notebook matches them
-- itself.
completionsJSON :: [String] -> [ModuleName] -> Ghc JSON
completionsJSON names home = do
  units <- hsc_units <$> getSession
  let modules = home ++ (listVisibleModuleNames units \\ home)
  pure $ JObject
    [ ("names", JArray (map JString names))
    , ("modules", JArray (map (JString . moduleNameString) modules))
    ]

-- The names in scope, qualified ones too (Prelude.map).
namesInScope :: Ghc [String]
namesInScope = map name <$> getRdrNamesInScope
  where
    name rdr = case rdr of
      Qual m occ -> moduleNameString m ++ "." ++ occNameString occ
      _ -> occNameString (rdrNameOcc rdr)

-- The names in scope as the page last had them: from ghcLoad, or from
-- ghcGhci when a line changed them (an import, a binding). ghcReset brings
-- back the load's.
{-# NOINLINE namesSent #-}
namesSent :: IORef [String]
namesSent = unsafePerformIO (newIORef [])

-- Run with these flags too, and then with the session's own again, as
-- the action ends in any way. A flag GHC doesn't take is reported as GHC
-- reports it, and the action isn't run.
-- Also returns which of the flags each dump is for: the one that turns its
-- DumpFlag on alone, or else the first that turns it on with others
-- (-ddump-tc-trace turns on -ddump-cs-trace too, which GHC prints within
-- it).
withFlags :: [String] -> Ghc SuccessFlag -> Ghc (SuccessFlag, DumpFlag -> Maybe String)
withFlags [] act = (,) <$> act <*> pure (const Nothing)
withFlags extra act = do
  logger <- getLogger
  dflags0 <- getSessionDynFlags
  reifyGhc $ \session -> do
    let parse dflags flags = reflectGhc (parseDynamicFlags logger dflags (map noLoc flags)) session
    parsed <- try (parse dflags0 extra)
    let failWith message = do
          cap <- readIORef capture
          forM_ (capMessages cap) $ \h -> hPutStrLn h message
          pure (Failed, const Nothing)
    case parsed of
      Left (e :: SomeException) -> failWith (displayException e)
      Right (_, leftover@(_ : _), _) ->
        failWith ("GHC doesn't take these flags: " ++ unwords (map unLoc leftover))
      Right (dflags1, [], _) -> do
        let none = dflags0 { dumpFlags = EnumSet.empty }
        turnsOn <- forM (filter ("-ddump-" `isPrefixOf`) extra) $ \flag -> do
          r <- try (parse none [flag])
          pure $ case r of
            Right (d, _, _) -> (flag, [f | f <- [toEnum 0 ..], dopt f d])
            Left (_ :: SomeException) -> (flag, [])
        let owner f = case [flag | (flag, [f']) <- turnsOn, f' == f] of
              flag : _ -> Just flag
              [] -> listToMaybe [flag | (flag, fs) <- turnsOn, f `elem` fs]
        ok <- reflectGhc (setSessionDynFlags dflags1 >> act) session
          `finally` reflectGhc (void (setSessionDynFlags dflags0)) session
        pure (ok, owner)

diagnosticJSON :: Diagnostic -> JSON
diagnosticJSON d = JObject
  [ ("file", JString (fromMaybe (dFile d) (stripPrefix "./" (dFile d))))
  , ("start", position (dStart d))
  , ("end", position (dEnd d))
  , ("severity", JString (dSeverity d))
  , ("code", maybe JNull (JNumber . fromIntegral) (dCode d))
  , ("message", JString (dMessage d))
  ]
  where
    position (line, column) =
      JObject [("line", JNumber line), ("column", JNumber column)]

-- A module, for GHCi's context: 9.12 takes its name.
iiModule :: Module -> InteractiveImport
#if __GLASGOW_HASKELL__ >= 914
iiModule = IIModule
#else
iiModule = IIModule . moduleName
#endif

-- Forget GHCi's bindings, what :set set (its flags are the interactive
-- context's) and how much of stdin the lines have read.
resetInteractive :: Ghc ()
resetInteractive = do
  env <- getSession
  dflags <- getSessionDynFlags
  setSession env { hsc_IC = emptyInteractiveContext dflags }
  liftIO (writeIORef ghciOptions defaultOptions >> forgetStdin)

----------------------------------------------------------------------
-- run

-- Runs main, with stdin read from /tmp/run/stdin, from the start. Its output
-- goes to the worker as it is written.
ghcRun :: IO JSString
ghcRun = fmap (toJSString . render) $ withState $ \st -> do
  (exitCode, _, _) <- capturing KeepDumps $ withInputs $
      bracket (snd <$> openStdin) hClose $ \inH -> withStdio inH $ \stderrH -> do
    r <- inSession st (interruptibly (execStmt "main" execOptions))
    case r of
      ExecComplete (Right _) _ -> pure 0
      ExecComplete (Left e) _ -> exceptionExitCode stderrH e
      ExecBreak {} -> pure 1
  pure (JObject [("exitCode", JNumber exitCode)], st)

exceptionExitCode :: Handle -> SomeException -> IO Int
exceptionExitCode h e = case fromException e of
  Just ExitSuccess -> pure 0
  Just (ExitFailure n) -> pure n
  -- As a shell reports a program stopped by Ctrl-C.
  Nothing | Just UserInterrupt <- fromException e -> do
    hPutStrLn h "Interrupted."
    pure 130
  Nothing -> do
    hPutStrLn h ("<interactive>: " ++ displayException e)
    pure 1

-- /tmp/run/stdin, and the text it was opened with. A missing file is empty.
openStdin :: IO (String, Handle)
openStdin = do
  let path = runDir ++ "/stdin"
  contents <- readFileStrict path `catch` \(_ :: IOException) -> "" <$ writeFile path ""
  h <- openFile path ReadMode
  hSetEncoding h utf8
  pure (contents, h)

-- Points the stdin, stdout and stderr handles, which the interpreted program
-- shares with the driver, at inH and /tmp/run. The handles are swapped in
-- place, since WASI has no dup2. stdout is line buffered and stderr
-- unbuffered, as on a terminal. inH is the caller's to close.
withStdio :: Handle -> (Handle -> IO a) -> IO a
withStdio inH act = do
  hFlush stdout
  hFlush stderr
  outH <- openFile (runDir ++ "/stdout") WriteMode
  errH <- openFile (runDir ++ "/stderr") WriteMode
  forM_ [outH, errH] (`hSetEncoding` utf8)
  hSetBuffering outH LineBuffering
  hSetBuffering errH NoBuffering
  a <- swapping stdin inH $ swapping stdout outH $ swapping stderr errH $
    act stderr `finally` (hFlush stdout >> hFlush stderr)
  mapM_ hClose [outH, errH]
  pure a

-- Gives the interpreted program the arguments in /tmp/run/args and the
-- environment in /tmp/run/env, and nothing else of the driver's: both are
-- the process's, which the program shares. Each argument, and each
-- NAME=value, ends with a NUL. A missing file is none.
withInputs :: IO a -> IO a
withInputs act = do
  args <- terminated <$> readInput "args"
  env <- map (fmap (drop 1) . break (== '=')) . terminated <$> readInput "env"
  saved <- Blank.getEnvironment
  withArgs args $ bracket_ (setEnvironment env) (setEnvironment saved) act
  where
    readInput name = readFileStrict (runDir ++ "/" ++ name) `catch` \(_ :: IOException) -> pure ""
    terminated s = case break (== '\0') s of
      (_, "") -> []
      (x, _ : rest) -> x : terminated rest
    setEnvironment vars = do
      mapM_ (Blank.unsetEnv . fst) =<< Blank.getEnvironment
      forM_ vars $ \(name, value) -> Blank.setEnv name value True

-- Gives target the state of with while act runs, and with the state target
-- ends with: getContents closes stdin's descriptor at the end of the input,
-- which closing with must then not close again.
swapping :: Handle -> Handle -> IO a -> IO a
swapping target with act = case (target, with) of
  (FileHandle _ tv, FileHandle _ wv) -> do
    replacement <- readMVar wv
    original <- swapMVar tv replacement
    act `finally` (swapMVar tv original >>= void . swapMVar wv)
  _ -> act

----------------------------------------------------------------------
-- ghci

-- The result: GHC's reply, and the names in scope after the line if it
-- changed them (else null), for the notebook's completion.
ghcGhci :: JSString -> IO JSString
ghcGhci inputJS = fmap (toJSString . render) $ withState $ \st -> do
  let input = dropWhile isSpace (fromJSString inputJS)
  -- :set args and :set prog, over the Inputs tab's.
  o <- readIORef ghciOptions
  let setInputs = maybe id withArgs (optArgs o) . maybe id withProgName (optProg o)
  -- What the line prints goes to the worker as it is written, after this.
  -- With its dumps where GHC makes them, among the messages.
  inH <- notebookStdin
  (reply, messages, _) <- capturing PrintDumps $ withInputs $ setInputs $ withStdio inH $ \stderrH ->
    inSession st (ghci stderrH input)
      `catch` \(e :: SomeException) -> pure (displayException e ++ "\n")
  names <- inSession st namesInScope
  sent <- readIORef namesSent
  changed <- if names == sent then pure False else True <$ writeIORef namesSent names
  pure (JObject
    [ ("reply", JString (messages ++ reply))
    , ("names", if changed then JArray (map JString names) else JNull)
    ], st)

-- The notebook's stdin: one stream across its lines, as a handle the lines
-- open is, and as stdin is in GHCi. It starts over when its text changes,
-- and with GHCi's bindings (resetInteractive).
{-# NOINLINE ghciStdin #-}
ghciStdin :: IORef (Maybe (String, Handle))
ghciStdin = unsafePerformIO (newIORef Nothing)

notebookStdin :: IO Handle
notebookStdin = do
  contents <- readFileStrict (runDir ++ "/stdin") `catch` \(_ :: IOException) -> pure ""
  readIORef ghciStdin >>= \case
    Just (opened, h) | opened == contents -> pure h
    _ -> do
      forgetStdin
      (opened, h) <- openStdin
      writeIORef ghciStdin (Just (opened, h))
      pure h

forgetStdin :: IO ()
forgetStdin = readIORef ghciStdin >>= mapM_ (hClose . snd) >> writeIORef ghciStdin Nothing

ghci :: Handle -> String -> Ghc String
ghci stderrH input
  | Just expr <- command "type" 1 = do
      ty <- handleSourceError (\e -> printException e >> pure Nothing) (Just <$> exprType TM_Inst expr)
      maybe (pure "") (\t -> showForUser (text expr <+> dcolon <+> pprSigmaType t)) ty
  | Just ty <- command "kind" 1 = do
      k <- handleSourceError (\e -> printException e >> pure Nothing) (Just . snd <$> typeKind True ty)
      maybe (pure "") (\t -> showForUser (text ty <+> dcolon <+> ppr t)) k
  | Just names <- command "info" 1 =
      handleSourceError (\e -> printException e >> pure "") $
        showForUser . vcat . intersperse (text "") =<< mapM infoDoc (words names)
  -- Unqualified, as the module being browsed sees its names.
  | Just m <- command "browse" 3 = browseDoc m >>= showWith neverQualify
  -- :s is :script, and :un :unadd.
  | Just str <- command "set" 2 = setCmd str
  | Just str <- command "unset" 3 = unsetCmd str
  | ":" `isPrefixOf` input = pure ("unknown command: " ++ takeWhile (not . isSpace) input ++ "\n")
  | all isSpace input = pure ""
  | otherwise = handleSourceError (\e -> printException e >> pure "") $ do
      o <- liftIO (readIORef ghciOptions)
      start <- liftIO getMonotonicTime
      flags <- getInteractiveDynFlags
      let pragmas = sourceOptions flags (stringToStringBuffer input) (execSourceFile execOptions)
      unless (null pragmas) $ setOptions (map unLoc pragmas) >>= liftIO . hPutStr stderrH
      result <- runCell input
      done <- case result of
        ExecComplete (Right bound) allocs -> pure (Just (bound, allocs))
        ExecComplete (Left e) _
          | Just UserInterrupt <- fromException e -> Nothing <$ liftIO (hPutStrLn stderrH "Interrupted.")
          | otherwise -> Nothing <$ liftIO (hPutStrLn stderrH ("*** Exception: " ++ displayException e))
        ExecBreak {} -> pure Nothing
      end <- liftIO getMonotonicTime
      -- +t and +s, after what the line printed, as GHCi prints them.
      forM_ done $ \(bound, allocs) -> do
        when (optTypes o) $ do
          let byName a b = compare (getOccString a) (getOccString b) <> leftmost_smallest (nameSrcSpan a) (nameSrcSpan b)
              toHeader = ShowSub { ss_how_much = ShowHeader (AltPpr Nothing), ss_forall = ShowForAllWhen }
          things <- catMaybes <$> mapM lookupName (sortBy byName bound)
          forM_ things $ \thing -> showForUser (pprTyThing toHeader thing) >>= liftIO . hPutStr stdout
        when (optStats o) $
          liftIO $ hPutStrLn stdout $
            "(" ++ showFFloat (Just 2) (end - start) " secs, " ++ thousands (toInteger allocs) ++ " bytes)"
      pure ""
  where
    -- A command, or a prefix of it at least `shortest` long, as GHCi
    -- accepts (:i for :info; :bro for :browse, since :b is :break).
    command name shortest = case words input of
      (':' : c) : _ | length c >= shortest, c `isPrefixOf` name ->
        Just (dropWhileEnd isSpace (dropWhile isSpace (drop (length c + 1) input)))
      _ -> Nothing
    thousands n = reverse (separate (reverse (show n)))
      where separate s = case splitAt 3 s of
              (chunk, rest@(_ : _)) -> chunk ++ "," ++ separate rest
              (chunk, []) -> chunk

showForUser :: SDoc -> Ghc String
showForUser doc = getNamePprCtx >>= (`showWith` doc)

-- With the flags that :set set.
showWith :: NamePprCtx -> SDoc -> Ghc String
showWith ctx doc = do
  dflags <- getInteractiveDynFlags
  units <- hsc_units <$> getSession
  pure (showSDocForUser dflags units ctx doc ++ "\n")

-- Follow GHCi.UI.runStmt. A non-statement is a module body, possibly
-- with several imports and declarations. Install each import before
-- checking the declarations, and keep it for subsequent cells.
runCell :: String -> Ghc ExecResult
runCell input = do
  flags <- getInteractiveDynFlags
  if isStmt (initParserOpts flags) input
    then interruptibly (execStmt input execOptions)
    else do
      env <- getSession
      let prefix = moduleNameString (moduleName (icInteractiveModule (hsc_IC env))) ++ "."
      setInteractiveDynFlags flags { dumpPrefix = prefix }
      hsmod <- liftIO $ hscParseModuleWithLocation env (execSourceFile execOptions) (execLineNumber execOptions) input
      mapM_ (addCellImport . unLoc) (hsmodImports hsmod)
      -- GHCi treats a lone function or variable binding as a let
      -- statement (#16089). Pattern bindings stay declarations.
      case hsmodDecls hsmod of
        [L l (ValD _ bind@FunBind{})] -> runBinding (locA l) bind
        [L l (ValD _ bind@VarBind{})] -> runBinding (locA l) bind
        decls -> do
          bound <- runParsedDecls decls
          pure (ExecComplete (Right bound) 0)
  where
    runBinding :: SrcSpan -> HsBind GhcPs -> Ghc ExecResult
    runBinding loc bind = do
      let binds = ValBinds NoAnnSortKey [L (noAnnSrcSpan loc) bind] []
          stmt = L (noAnnSrcSpan loc) (LetStmt noAnn (HsValBinds noAnn binds))
      interruptibly (execStmt' stmt input execOptions)

-- As in GHCi.UI.addNotSubsumed, retain distinct aliases and import
-- lists. Even after "import M", "import M (x)" must check that M exports x.
addCellImport :: ImportDecl GhcPs -> Ghc ()
addCellImport decl = do
  ctx <- getContext
  let new = IIDecl decl
  unless (any (`subsumes` new) ctx) $
    setContext (new : filter (not . subsumes new) ctx)
  where
    subsumes (IIDecl a) (IIDecl b) =
      unLoc (ideclName a) == unLoc (ideclName b)
      && ideclAs a == ideclAs b
#if __GLASGOW_HASKELL__ >= 914
      && convImportLevel (ideclLevelSpec a) == convImportLevel (ideclLevelSpec b)
#endif
      && (not (isImportDeclQualified (ideclQualified a)) || isImportDeclQualified (ideclQualified b))
      && covers (ideclImportList a) (ideclImportList b)
    subsumes _ _ = False
    covers _ (Just (Exactly, L _ [])) = True
    covers (Just (Exactly, L _ xs)) (Just (Exactly, L _ ys)) = all (`elem` xs) ys
    covers a b = a == b

-- :info, as GHCi's infoThing: every thing the name could refer to, with
-- its fixity and instances. Children of a thing in the list are left out
-- (the constructors of a type, say).
infoDoc :: String -> Ghc SDoc
infoDoc str = do
  names <- toList <$> parseName str
  stuff <- catMaybes <$> mapM (getInfo False) names
  let things = mkNameSet [getName t | (t, _, _, _, _) <- stuff]
      hasParent (t, _, _, _, _) =
        maybe False ((`elemNameSet` things) . getName) (tyThingParent_maybe t)
  pure $ vcat $ intersperse (text "") $ map pprInfo (filter (not . hasParent) stuff)
  where
    pprInfo (thing, fixity, clsInsts, famInsts, docs) =
      docs
        $$ pprTyThingInContextLoc thing
        $$ (if fixity /= defaultFixity || isSymOcc (getOccName thing)
              then ppr fixity <+> pprInfixName (getName thing)
              else empty)
        $$ vcat (map pprInstance clsInsts)
        $$ vcat (map pprFamInst famInsts)

-- :browse, as GHCi's browseModule without its !: what a module exports,
-- in source order for a module of the playground's and by name otherwise.
-- With no module, the playground's (the one in scope).
browseDoc :: String -> Ghc SDoc
browseDoc arg = do
  m <- case words arg of
    [name] -> lookupModule (mkModuleName name) Nothing
    [] -> do
      ctx <- getContext
      case [m | IIModule m <- ctx] of
#if __GLASGOW_HASKELL__ >= 914
        m : _ -> pure m
#else
        m : _ -> lookupModule m Nothing
#endif
        [] -> liftIO (throwIO (userError "no module to browse; name one"))
    _ -> liftIO (throwIO (userError "usage: :browse [module]"))
  modInfo <- getModuleInfo m
  home <- moduleIsInterpreted m
  case modInfo of
    Nothing -> liftIO (throwIO (userError ("unknown module: " ++ moduleNameString (moduleName m))))
    Just mi -> do
      let names = modInfoExports mi
          ordered
            | home = sortBy (leftmost_smallest `on` nameSrcSpan) names
            | otherwise = sortOn getOccString names
      things <- catMaybes <$> mapM lookupName ordered
      let exported = mkNameSet names
          hasParent t = maybe False ((`elemNameSet` exported) . getName) (tyThingParent_maybe t)
          -- A type with its exported constructors, fields and methods.
          showExported = ShowSub
            { ss_how_much = ShowSome (Just (`elemOccSet` mkOccSet (map getOccName names))) (AltPpr Nothing)
            , ss_forall = ShowForAllWhen
            }
      pure $ vcat [pprTyThing showExported t | t <- things, not (hasParent t)]

----------------------------------------------------------------------
-- :set and :unset

-- What :set sets besides flags: GHCi's options (+t and +s) and the
-- arguments and program name that a line sees, in place of the
-- Inputs tab's. Forgotten with GHCi's bindings (resetInteractive), as the
-- flags are.
data Options = Options
  { optTypes :: Bool
  , optStats :: Bool
  , optArgs :: Maybe [String]
  , optProg :: Maybe String
  }

defaultOptions :: Options
defaultOptions = Options False False Nothing Nothing

{-# NOINLINE ghciOptions #-}
ghciOptions :: IORef Options
ghciOptions = unsafePerformIO (newIORef defaultOptions)

modifyOptions :: (Options -> Options) -> Ghc ()
modifyOptions = liftIO . modifyIORef' ghciOptions

-- What GHCi's :set takes that the notebook has no use for.
unsupportedSettings :: [String]
unsupportedSettings = ["prompt", "prompt-cont", "prompt-function", "prompt-cont-function", "editor", "stop", "local-config"]

-- :set, as GHCi's setCmd. Flags go to the interactive context only, as
-- with :seti, so that the modules compile as they would without the
-- notebook; and they last as GHCi's bindings do, until the next load or
-- reset, after which the notebook runs its cells again.
setCmd :: String -> Ghc String
setCmd str = case break isSpace str of
  ("", _) -> showOptions False
  ("-a", "") -> showOptions True
  ("args", rest) -> withArguments rest $ \args -> "" <$ modifyOptions (\o -> o { optArgs = Just args })
  ("prog", rest) -> withArguments rest $ \case
    [prog] -> "" <$ modifyOptions (\o -> o { optProg = Just prog })
    _ -> pure "syntax: :set prog <progname>\n"
  (setting, _) | setting `elem` unsupportedSettings ->
    pure (":set " ++ setting ++ " isn't supported in the notebook\n")
  _ -> withArguments str setOptions

setOptions :: [String] -> Ghc String
setOptions wds = do
  let (plus, minus) = partitionEithers (map plusOption wds)
  replies <- mapM (setOption True) plus
  flagsReply <- if null minus then pure "" else newFlags minus
  pure (concat replies ++ flagsReply)

-- :unset, as GHCi's unsetOptions: -ffoo is undone by -fno-foo, and -XFoo
-- by -XNoFoo.
unsetCmd :: String -> Ghc String
unsetCmd str = case unknown of
  opt : _ -> pure ("unknown option: '" ++ opt ++ "'\n")
  [] -> do
    settingReplies <- forM settings' $ \case
      "args" -> "" <$ modifyOptions (\o -> o { optArgs = Nothing })
      "prog" -> "" <$ modifyOptions (\o -> o { optProg = Nothing })
      setting -> pure (":unset " ++ setting ++ " isn't supported in the notebook\n")
    optionReplies <- mapM (setOption False) plus
    let replies = concat settingReplies ++ concat optionReplies
    case mapM reverseFlag minus of
      Left flag -> pure (replies ++ "don't know how to reverse " ++ flag ++ "\n")
      Right [] -> pure replies
      Right flags -> (replies ++) <$> newFlags flags
  where
    (minus, rest1) = partition ("-" `isPrefixOf`) (words str)
    (plus, rest2) = partitionEithers (map plusOption rest1)
    (settings', unknown) = partition (`elem` ("args" : "prog" : unsupportedSettings)) rest2
    reverseFlag = \case
      '-' : 'f' : flag -> Right ("-fno-" ++ flag)
      '-' : 'X' : flag -> Right ("-XNo" ++ flag)
      flag -> Left flag

plusOption :: String -> Either String String
plusOption = \case
  '+' : opt -> Left opt
  other -> Right other

-- Turns +t or +s on or off. GHCi's other options aren't supported: +m
-- (the notebook's cells take many lines anyway), +r and +c.
setOption :: Bool -> String -> Ghc String
setOption enable = \case
  "t" -> "" <$ modifyOptions (\o -> o { optTypes = enable })
  "s" -> "" <$ modifyOptions (\o -> o { optStats = enable })
  opt
    | opt `elem` ["m", "r", "c"] -> pure ("+" ++ opt ++ " isn't supported in the notebook\n")
    | otherwise -> pure ("unknown option: '" ++ opt ++ "'\n")

-- The words of :set's argument, as GHCi splits them: a word may be a
-- Haskell string ("a b"), and the whole a list of them.
withArguments :: String -> ([String] -> Ghc String) -> Ghc String
withArguments str k = case toArgs (mkRealSrcLoc (mkFastString "<interactive>") 1 1) str of
  Left err -> pure (err ++ "\n")
  Right args -> k (map unLoc args)

-- Adds flags to the interactive context's, as GHCi's newDynFlags does for
-- :seti. Every package is exposed already, so package flags are refused
-- rather than half applied.
newFlags :: [String] -> Ghc String
newFlags flags = handleSourceError (\e -> printException e >> pure "") $ do
  logger <- getLogger
  idflags0 <- getInteractiveDynFlags
  (idflags1, leftovers, warns) <- parseDynamicFlags logger idflags0 (map noLoc flags)
  liftIO $ printOrThrowDiagnostics logger (initPrintConfig idflags1) (initDiagOpts idflags1) (GhcDriverMessage <$> warns)
  if packageFlagsChanged idflags1 idflags0
    then pure "package flags can't be set in the notebook\n"
    else do
      setInteractiveDynFlags idflags1
      -- As GHCi's installInteractivePrint.
      forM_ (interactivePrint idflags1) $ \f -> do
        found <- toList <$> parseName f
        forM_ (listToMaybe found) $ \n ->
          modifySession $ \env -> env { hsc_IC = setInteractivePrintName (hsc_IC env) n }
      pure (concatMap (unrecognised . unLoc) leftovers)
  where
    unrecognised f =
      "unrecognised flag: " ++ f ++ "\n"
        ++ case nubOrd (flagSuggestions allNonDeprecatedFlags f) of
          [] -> ""
          suggestions -> "did you mean one of:\n" ++ unlines (map ("  " ++) suggestions)

-- :set alone, as GHCi's showOptions: the options, and the flags that
-- aren't as GHC has them by default (all of them, with -a).
showOptions :: Bool -> Ghc String
showOptions showAll = do
  o <- liftIO (readIORef ghciOptions)
  dflags <- getInteractiveDynFlags
  let lang = fromMaybe defaultLanguage (language dflags)
      defaults = defaultDynFlags (settings dflags)
      showSetting :: String -> String -> DynFlags -> (flag -> DynFlags -> Bool) -> FlagSpec flag -> SDoc
      showSetting onPrefix offPrefix base test spec
        | not showAll && test (flagSpecFlag spec) base == isOn = empty
        | isOn = text (onPrefix ++ flagSpecName spec)
        | otherwise = text (offPrefix ++ flagSpecName spec)
        where isOn = test (flagSpecFlag spec) dflags
      ghciFlags =
        [ Opt_PrintExplicitForalls, Opt_PrintExplicitKinds, Opt_PrintUnicodeSyntax, Opt_PrintBindResult
        , Opt_BreakOnException, Opt_BreakOnError, Opt_PrintEvldWithShow ]
      (ghciSpecs, otherSpecs) = partition ((`elem` ghciFlags) . flagSpecFlag) fFlags
      section title specs = text title $$ nest 2 (vcat specs)
  showForUser $ vcat
    [ text ("options currently set: "
        ++ case ["+t" | optTypes o] ++ ["+s" | optStats o] of
          [] -> "none."
          opts -> unwords opts)
    , text "base language is:" <+> ppr lang
    , section (if showAll then "all active language options:" else "with the following modifiers:")
        (map (showSetting "-X" "-XNo" (defaults `lang_set` Just lang) xopt) xFlags)
    , section "GHCi-specific dynamic flag settings:" (map (showSetting "-f" "-fno-" defaults gopt) ghciSpecs)
    , section "other dynamic, non-language, flag settings:" (map (showSetting "-f" "-fno-" defaults gopt) otherSpecs)
    , section "warning settings:" (map (showSetting "-W" "-Wno-" defaults wopt) wWarningFlags)
    ]

-- The flags that the notebook completes after :set and :unset, one per
-- line: as GHCi's completeSetOptions, those that aren't deprecated. The
-- same for every session, so the page asks once, and orders them.
ghcFlags :: IO JSString
ghcFlags = pure (toJSString (unlines allNonDeprecatedFlags))

----------------------------------------------------------------------
-- interrupt

-- The thread evaluating the program or a GHCi statement, if any.
{-# NOINLINE evaluating #-}
evaluating :: IORef (Maybe ThreadId)
evaluating = unsafePerformIO (newIORef Nothing)

-- Evaluates a statement, which ghcInterrupt can interrupt. The interrupt
-- is thrown to this thread, and GHC's interpreter passes it on to the
-- thread that runs the statement, as for Ctrl-C in GHCi.
interruptibly :: Ghc a -> Ghc a
interruptibly m = reifyGhc $ \session -> do
  me <- myThreadId
  bracket_ (writeIORef evaluating (Just me)) (writeIORef evaluating Nothing) (reflectGhc m session)

-- Interrupts the program or the GHCi statement being evaluated. It runs
-- while ghcRun or ghcGhci does, so it doesn't take the session. GHC itself
-- (loading, type checking) can't be interrupted.
ghcInterrupt :: IO ()
ghcInterrupt = readIORef evaluating >>= mapM_ (`throwTo` UserInterrupt)

----------------------------------------------------------------------
-- reset

ghcReset :: IO ()
ghcReset = withState $ \st -> do
  inSession st $ do
    resetInteractive
    setContext (stContext st)
    namesInScope >>= liftIO . writeIORef namesSent
  pure ((), st)

----------------------------------------------------------------------
-- header

-- A module's header, as GHC's parser reads it (the header and the imports,
-- not the rest, so that the body's syntax doesn't matter): the module's
-- name and where it is, from line and column to line and column as GHC
-- counts them; null if there is no header. ok is false if it doesn't parse.
ghcHeader :: JSString -> IO JSString
ghcHeader sourceJS = fmap (toJSString . render) $ withState $ \st -> do
  opts <- initParserOpts <$> inSession st getSessionDynFlags
  let buf = stringToStringBuffer (fromJSString sourceJS)
      result = case unP parseHeader (initParserState opts buf (mkRealSrcLoc (mkFastString "header") 1 1)) of
        PFailed _ -> JObject [("ok", JBool False)]
        POk _ (L _ hsmod) -> JObject [("ok", JBool True), ("module", maybe JNull nameJSON (hsmodName hsmod))]
  pure (result, st)
  where
    nameJSON name = case getLocA name of
      RealSrcSpan s _ -> JObject
        [ ("name", JString (moduleNameString (unLoc name)))
        , ("start", position (srcSpanStartLine s) (srcSpanStartCol s))
        , ("end", position (srcSpanEndLine s) (srcSpanEndCol s))
        ]
      _ -> JNull
    position line column = JObject [("line", JNumber line), ("column", JNumber column)]

----------------------------------------------------------------------
-- highlight

sourceOptions :: DynFlags -> StringBuffer -> FilePath -> [Located String]
sourceOptions flags buf file = snd (getOptions (initParserOpts flags)
#if __GLASGOW_HASKELL__ >= 1000
  (initSourceErrorContext flags)
#endif
#if __GLASGOW_HASKELL__ >= 914
  (supportedLanguagesAndExtensions (platformArchOS (targetPlatform flags)))
#endif
  buf file)

-- What a module's text is made of, for highlighting, as GHC's parser reads
-- it (the lexer alone can't tell: layout and some tokens depend on the
-- parser): the spans of names, literals, comments and the other tokens,
-- from the parsed module and its exact-print annotations. The module's
-- LANGUAGE pragmas are in effect. ok is false if it doesn't parse.
--
-- A span is [kind, start line, start column, end line, end column], as GHC
-- counts them, and for a qualified name the length of its qualifier
-- (`Data.Map.`). Kinds: var and varsym (variables, type variables and
-- fields), con and consym (data constructors), type and typesym (types and
-- classes), lit, comment, and token (a keyword, a reserved symbol or
-- punctuation, which the page tells apart by the text).
ghcHighlight :: JSString -> IO JSString
ghcHighlight sourceJS = fmap (toJSString . render) $ withState $ \st -> do
  let buf = stringToStringBuffer (fromJSString sourceJS)
  result <- inSession st $ do
    dflags0 <- getSessionDynFlags
    let pragmas = sourceOptions dflags0 buf "highlight.hs"
#if __GLASGOW_HASKELL__ >= 914
    logger <- getLogger
    let applyPragmas = parseDynamicFilePragma logger dflags0 pragmas
#else
    let applyPragmas = parseDynamicFilePragma dflags0 pragmas
#endif
    dflags1 <- liftIO $ (fstOf3 <$> applyPragmas) `catch` \(_ :: SomeException) -> pure dflags0
    -- Comments are kept, in the annotations.
    let dflags = gopt_set dflags1 Opt_KeepRawTokenStream
    pure $ case unP Parser.parseModule (initParserState (initParserOpts dflags) buf (mkRealSrcLoc (mkFastString "highlight.hs") 1 1)) of
      PFailed _ -> JObject [("ok", JBool False)]
      POk _ (L _ hsmod) -> JObject [("ok", JBool True), ("spans", JArray (map spanJSON (highlights hsmod)))]
  pure (result, st)
  where
    fstOf3 (a, _, _) = a
    spanJSON (kind, s, qual) = JArray $
      [ JString kind
      , JNumber (srcSpanStartLine s), JNumber (srcSpanStartCol s)
      , JNumber (srcSpanEndLine s), JNumber (srcSpanEndCol s)
      ] ++ [JNumber q | q > 0]
      where q = qual

-- The spans, by a walk over the whole module. A located name, literal or
-- comment is one span, and the walk doesn't go inside it. Every other
-- location in an annotation is a token's; but an annotation's own place
-- (EpAnn's first field, `entry`) is its node's, and a layout list's anchor
-- (AnnList's first field, `al_anchor`) is where its items start; and so is
-- a node's own location, when it is a bare EpaLocation (LocatedE).
highlights :: Data a => a -> [(String, RealSrcSpan, Int)]
highlights x
  | Just (L l n) <- cast x :: Maybe (LocatedN RdrName) = at (getLocA (L l ())) (nameKind n) (qualifier n)
  | Just (L l e) <- cast x :: Maybe (LHsExpr GhcPs), literalExpr e = at (getLocA (L l ())) "lit" 0
  | Just (L l p) <- cast x :: Maybe (LPat GhcPs), LitPat {} <- p = at (getLocA (L l ())) "lit" 0
  | Just (L l t) <- cast x :: Maybe (LHsType GhcPs), HsTyLit {} <- t = at (getLocA (L l ())) "lit" 0
  | Just (L l _) <- cast x :: Maybe (LocatedAn NoEpAnns (HsOverLit GhcPs)) = at (getLocA (L l ())) "lit" 0
  | Just (L l _) <- cast x :: Maybe LEpaComment = epa "comment" l
  | Just l <- cast x :: Maybe EpaLocation = epa "token" l
  | tyConName (typeRepTyCon (typeOf x)) == "GenLocated" =
      gmapQi 0 (\l -> if isJust (cast l :: Maybe EpaLocation) then [] else highlights l) x
        ++ gmapQi 1 highlights x
  | tyConName (typeRepTyCon (typeOf x)) `elem` ["EpAnn", "AnnList"] =
      concat [gmapQi i highlights x | i <- [1 .. length (gmapQ (const ()) x) - 1]]
  | otherwise = concat (gmapQ highlights x)
  where
    at (RealSrcSpan s _) kind qual = [(kind, s, qual)]
    at _ _ _ = []
    epa kind (EpaSpan s) = at s kind 0
    epa _ _ = []
    literalExpr = \case
      HsLit {} -> True
      HsOverLit {} -> True
      _ -> False
    nameKind n =
      let occ = rdrNameOcc n
          base | isTcOcc occ = "type" | isDataOcc occ = "con" | otherwise = "var"
      in if isSymOcc occ then base ++ "sym" else base
    qualifier = \case
      Qual m _ -> length (moduleNameString m) + 1
      _ -> 0

----------------------------------------------------------------------
-- Flags that other flags imply

-- For the Dumps tab's flags page. The arguments are the flags it offers and
-- those picked, one per line. A flag's effect is what it changes, alone,
-- in the session's flags without dumps: the dump flags and the general
-- flags that it turns on and off. A flag is on when a picked flag's effect
-- has all of its own (-dsuppress-all has -dsuppress-uniques's, and
-- -ddump-tc-trace -ddump-cs-trace's), and more if it is picked itself: two
-- picked flags that do the same don't hold each other on. A picked flag is
-- off when, with all the picked flags, its effect isn't there.
-- The result: {ok, on: {flag: by}, off: {flag: by or null}}, where by is
-- the picked flag that does it.
ghcFlagStates :: JSString -> JSString -> IO JSString
ghcFlagStates offeredJS selectedJS = fmap (toJSString . render) $ withState $ \st -> do
  let offered = filter (not . null) (lines (fromJSString offeredJS))
      selected = filter (not . null) (lines (fromJSString selectedJS))
  result <- inSession st $ do
    logger <- getLogger
    dflags0 <- getSessionDynFlags
    let base = dflags0 { dumpFlags = EnumSet.empty }
        parse flags = reifyGhc $ \session -> do
          r <- try (reflectGhc (parseDynamicFlags logger base (map noLoc flags)) session)
          pure $ case r of
            Right (d, [], _) -> Just d
            Right _ -> Nothing
            Left (_ :: SomeException) -> Nothing
        flagsOf d =
          [ "D" ++ show f | f <- [toEnum 0 ..] :: [DumpFlag], dopt f d ]
            ++ [ "G" ++ show f | f <- [toEnum 0 ..] :: [GeneralFlag], gopt f d ]
        baseState = flagsOf base
    effects <- forM offered $ \flag -> do
      d <- parse [flag]
      pure $ (,) flag $ case d of
        Nothing -> ([], [])
        Just d' -> let s = flagsOf d' in (s \\ baseState, baseState \\ s)
    combined <- parse selected
    pure $ case combined of
      Nothing -> JObject [("ok", JBool False)]
      Just d ->
        let now = flagsOf d
            effect f = fromMaybe ([], []) (lookup f effects)
            covers (ons, offs) (ons', offs') = all (`elem` ons) ons' && all (`elem` offs) offs'
            impliedBy f =
              listToMaybe
                [ g
                | g <- selected, g /= f
                , let e = effect f, e /= ([], [])
                , covers (effect g) e
                , f `notElem` selected || effect g /= e
                ]
            undone f =
              let (ons, offs) = effect f
              in not (all (`elem` now) ons && not (any (`elem` now) offs))
            undoneBy f =
              let (ons, offs) = effect f
              in listToMaybe [g | g <- selected, g /= f, let (ons', offs') = effect g, any (`elem` offs') ons || any (`elem` ons') offs]
        in JObject
          [ ("ok", JBool True)
          , ("on", JObject [(f, JString g) | f <- offered, Just g <- [impliedBy f]])
          , ("off", JObject [(f, maybe JNull JString (undoneBy f)) | f <- selected, f `elem` offered, undone f])
          ]
  pure (result, st)

----------------------------------------------------------------------
-- Identifiers, for the page's hover

-- An identifier where it occurs: its span, its name, its Unique (the
-- renamer's), its type if the typechecker gave it one, and, for a name
-- from another module, that module.
data Ident = Ident RealSrcSpan String String (Maybe String) (Maybe String)

-- What the current load found, by file, for each module that typechecked.
{-# NOINLINE identsFound #-}
identsFound :: IORef [(FilePath, [JSON])]
identsFound = unsafePerformIO (newIORef [])

-- Called at the end of each module's typechecking. The renamed source is
-- kept (renamedResultAction), and with the typechecked bindings it is
-- what GHC would write to a .hie file; here the tree stays in memory, so
-- its names are the renamer's own, Uniques and all.
identsPlugin :: Plugin
identsPlugin = defaultPlugin
  -- GHC keeps the renamed source only when something asks for it (as
  -- -ddump-rn-ast does). Asked here, before it would be dropped.
  { renamedResultAction = \_ env grp -> pure
      ( env { tcg_rn_decls = tcg_rn_decls env <|> Just emptyRnGroup
            , tcg_rn_exports = tcg_rn_exports env <|> Just [] }
      , grp )
  , typeCheckResultAction = \_ ms env -> do
      ctx <- Tc.getNamePprCtx
      hscEnv <- Tc.getTopEnv
      -- Kinds as Type, not *.
      let shown = showSDocForUser (xopt_unset (hsc_dflags hscEnv) LangExt.StarIsType) (hsc_units hscEnv) ctx
          this = ms_mod ms
      forM_ (getRenamedStuff env) $ \rn -> do
        let (asts, _) = enrichHie (tcg_binds env) rn (tcg_ev_binds env) (tcg_insts env) (tcg_tcs env) (tcg_type_env env)
            occurrences =
              [ (fromMaybe file (stripPrefix "./" file), astIdents ast)
              | (HiePath fs, ast) <- M.toList (getAsts asts)
              , let file = unpackFS fs
              ]
            -- The type that a name has where the typechecker saw it.
            typed = mkNameEnv [(n, t) | (_, os) <- occurrences, (_, n, Just t) <- os]
            -- A name that it didn't see with one (in a signature, an import
            -- list, an instance's method; a constructor, a type) has the
            -- type of its thing: from this module, if it is from here, or
            -- else from GHC's own things, or an interface already loaded.
            -- (Only an external name can be in an interface: asking for
            -- an internal one, a type variable say, is a panic.)
            thing n = case lookupTypeEnv (tcg_type_env env) n <|> wiredInNameTyThing_maybe n of
              Just t -> pure (Just t)
              Nothing
                | isExternalName n -> liftIO $ lookupType hscEnv n `catch` \(_ :: SomeException) -> pure Nothing
                | otherwise -> pure Nothing
            thingType = \case
              AnId i -> Just (pprSigmaType (idType i))
#if __GLASGOW_HASKELL__ >= 1000
              -- Its arrows are linear; they print as such only with
              -- LinearTypes on, as the context comes from the flags.
              AConLike (RealDataCon dc) -> Just (pprSigmaType (dataConWrapperType dc))
#else
              AConLike (RealDataCon dc) -> Just (pprSigmaType (dataConDisplayType False dc))
#endif
              -- A type's or a class's kind.
              ATyCon tc -> Just (ppr (tyConKind tc))
              _ -> Nothing
            ident (s, n, t) = do
              doc <- case t <|> lookupNameEnv typed n of
                Just ty -> pure (Just (pprSigmaType ty))
                Nothing -> (>>= thingType) <$> thing n
              pure $ Ident s (getOccString n) (show (nameUnique n)) (shown <$> doc)
                (moduleNameString . moduleName <$> mfilter (/= this) (nameModule_maybe n))
        found <- forM occurrences $ \(file, os) -> (,) file <$> mapM ident os
        -- Rendered here, so that anything amiss costs the page this
        -- module's identifiers, and not GHC the load.
        let rendered = [(file, map identJSON is) | (file, is) <- found]
            forced = sum [length (render j) | (_, js) <- rendered, j <- js]
        liftIO $ try (evaluate forced) >>= \case
          Right _ -> modifyIORef' identsFound (rendered ++)
          Left (_ :: SomeException) -> pure ()
      pure env
  , pluginRecompile = purePlugin
  }

-- Each name in the source, where it is, with its type if the typechecker
-- saw it with one there.
astIdents :: HieAST Type -> [(RealSrcSpan, Name, Maybe Type)]
astIdents node =
  [ (nodeSpan node, n, identType details)
  -- The names that the source has, not those that GHC adds; but what is
  -- known of each from anywhere at this place. GHC typechecks a do block
  -- as the binds and lambdas it stands for, which it marks as generated:
  -- there `print` and `name`, of `name <- getLine; print name`, have their
  -- types, at the places they have in the source.
  | let origins = getSourcedNodeInfo (sourcedNodeInfo node)
  , Just info <- [M.lookup SourceInfo origins]
  , let known = M.unionsWith (<>) (map nodeIdentifiers (M.elems origins))
  , (Right n, _) <- M.toList (nodeIdentifiers info)
  , Just details <- [M.lookup (Right n) known]
  -- Not the dictionaries that the typechecker adds.
  , not (any isEvidence (identInfo details))
  ]
    ++ concatMap astIdents (nodeChildren node)
  where
    isEvidence = \case
      EvidenceVarBind {} -> True
      EvidenceVarUse -> True
      _ -> False

identJSON :: Ident -> JSON
identJSON (Ident s name unique ty from) = JArray
  [ JNumber (srcSpanStartLine s), JNumber (srcSpanStartCol s)
  , JNumber (srcSpanEndLine s), JNumber (srcSpanEndCol s)
  , JString name, JString unique, maybe JNull JString ty, maybe JNull JString from
  ]

----------------------------------------------------------------------
-- JSON

data JSON
  = JNull
  | JBool Bool
  | JNumber Int
  | JString String
  | JArray [JSON]
  | JObject [(String, JSON)]

render :: JSON -> String
render = \case
  JNull -> "null"
  JBool b -> if b then "true" else "false"
  JNumber n -> show n
  JString s -> string s
  JArray xs -> "[" ++ commas (map render xs) ++ "]"
  JObject kvs -> "{" ++ commas [string k ++ ":" ++ render v | (k, v) <- kvs] ++ "}"
  where
    commas = foldr (\a b -> if null b then a else a ++ "," ++ b) ""
    string s = "\"" ++ concatMap escape s ++ "\""
    escape = \case
      '"' -> "\\\""
      '\\' -> "\\\\"
      '\n' -> "\\n"
      '\r' -> "\\r"
      '\t' -> "\\t"
      c | ord c < 0x20 -> "\\u" ++ hex4 (ord c)
        | otherwise -> [c]
    hex4 n = [hexDigit (n `div` 16 ^ i `mod` 16) | i <- [3, 2, 1, 0 :: Int]]
    hexDigit d = "0123456789abcdef" !! d
