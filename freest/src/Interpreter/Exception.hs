{- |
Module      :  Interpreter.Exception
Copyright   :  © The FreeST Team
Maintainer  :  freest-lang@listas.ciencias.ulisboa.pt

Runtime exceptions raised by the interpreter.
-}
module Interpreter.Exception
  ( ExceptionCtx
  , subexception
  , Exception(..)
  , attachSpan
  , attachFreeVarsExp
  , attachFreeVarsExpList
  , attachFreeVarsDecls
  , attachFreeVarsPatRHS
  , attachCtx
  , handleCaughtException
  , handleUncaughtException
  , raiseOnZap
  , clearBuffers
  , printException
  , reportThreadFailure
  ) where

import Control.Concurrent.STM ( atomically, readTQueue, writeTQueue, tryReadTQueue )
import Control.Exception qualified as E
import Data.Map qualified as Map
import Data.Maybe ( mapMaybe )
import Data.Set qualified as Set
import System.Exit ( ExitCode )
import System.IO ( BufferMode(BlockBuffering), hFlush, hPutStrLn, hSetBuffering, stderr )

import Compiler.Bug ( reportBug )
import Interpreter.Value ( Value(..), ValueCtx, ctxLookup )
import Syntax.Base ( Span, Located(..), Variable, nullSpan )
import Syntax.Expression ( KindedExp, freeVars, KindedLetDecl, freeVarsDecls, Pat, allVarsPat, RHS, freeVarsRHS )
import Syntax.Kind ( Multiplicity(..) )
import UI.Error ( Source, header, snippet )

-- | An environment, composed of bindings from exception names to the names
-- of their immediate exception supertypes
type ExceptionCtx = Map.Map String String

-- | Checks whether the first exception name is a subexception of the second.
subexception :: ExceptionCtx -> String -> String -> Bool
subexception xctx ix iX = ix == iX || (ix /= "Exception" && case xctx Map.!? ix of
  Just iX' -> subexception xctx iX' iX
  Nothing -> False)

-- | A runtime error raised by the interpreter.
data Exception
  = NonExhaustivePatterns Span
  | BlockedIndefinitely Span String
  | UserError Span String
  | RuntimeException Span String [Value] (Set.Set Variable) ValueCtx -- span name payload (variables to zap) (ctx on raise)

instance Located Exception where
  getSpan = \case
    NonExhaustivePatterns s -> s
    BlockedIndefinitely s _ -> s
    UserError s _ -> s
    RuntimeException s _ _ _ _ -> s
  setSpan s = \case
    NonExhaustivePatterns _ -> NonExhaustivePatterns s
    BlockedIndefinitely _ msg -> BlockedIndefinitely s msg
    UserError _ msg -> UserError s msg
    RuntimeException _ msg vals vars ctx -> RuntimeException s msg vals vars ctx

instance Show Exception where
  show e = show (getSpan e) ++ ": exception:\n" ++ message e

instance E.Exception Exception

-- | The message text of an exception (mirrors 'UI.Error.toMessage').
message :: Exception -> String
message = \case
  NonExhaustivePatterns _ -> "Non-exhaustive patterns"
  BlockedIndefinitely _ msg -> msg
  UserError _ msg -> msg
  RuntimeException _ msg _ _ _ -> msg

-- | Attach a span to an exception, but only if the exception has none yet.
-- Enclosing 'App' layers keep the innermost span rather than clobbering it
-- with their own outer call site.
attachSpan :: Span -> Exception -> Exception
attachSpan s e
  | getSpan e == nullSpan = setSpan s e
  | otherwise             = e

-- | Attach the free variables of the given expression to the variables stored
-- in the exception so that they can be zapped later if inside the exception's
-- context. Continue propagating the exception with the variables attached.
attachFreeVarsExp :: KindedExp -> Exception -> IO a
attachFreeVarsExp exp (RuntimeException s x vals vars xCtx) =
  E.throwIO $ RuntimeException s x vals (freeVars exp `Set.union` vars) xCtx
attachFreeVarsExp _ x = E.throwIO x

-- | Attach the free variables of the given list of expressions to the variables
-- stored in the exception so that they can be zapped later if inside the exception's
-- context. Continue propagating the exception with the variables attached.
attachFreeVarsExpList :: [KindedExp] -> Exception -> IO a
attachFreeVarsExpList exps (RuntimeException s x vals vars xCtx) =
  E.throwIO $ RuntimeException s x vals (Set.unions (map freeVars exps) `Set.union` vars) xCtx
attachFreeVarsExpList _ x = E.throwIO x

-- | Attach the free variables of the given list of let declarations to the
-- variables stored in the exception so that they can be zapped later if inside
-- the exception's context. Continue propagating the exception with the variables
-- attached.
attachFreeVarsDecls :: [KindedLetDecl] -> Exception -> IO a
attachFreeVarsDecls ds (RuntimeException s x vals vars xCtx) =
  E.throwIO $ RuntimeException s x vals (Set.unions (map freeVarsDecls ds) `Set.union` vars) xCtx
attachFreeVarsDecls _ x = E.throwIO x

-- | Attach the free variables of the given RHS, without the variables in the
-- given pat variables, to the variables stored in the exception so that they can
-- be zapped later if inside the exception's context. Continue propagating the
-- exception with the variables attached.
attachFreeVarsPatRHS :: (Pat pat, RHS x) -> Exception -> IO a
attachFreeVarsPatRHS (pat, rhs) (RuntimeException s x vals vars xCtx) =
  E.throwIO $ RuntimeException s x vals (freeVarsRHS rhs Set.\\ allVarsPat pat `Set.union` vars) xCtx
attachFreeVarsPatRHS _ x = E.throwIO x

-- | Attach the given value context to the context stored in the exception so that
-- a function which calls another function that raises an exception can also add
-- its own context to the exception, and then the free variables of its continuation
-- will be present in the added context. Continue propagating the exception with the
-- context attached.
attachCtx :: ValueCtx -> Exception -> IO a
attachCtx ctx (RuntimeException s x vals vars xCtx) = E.throwIO $ RuntimeException s x vals vars (ctx `Map.union` xCtx)
attachCtx _ x = E.throwIO x

-- | Clear the buffers of all variables stored in the exception that are present in its value context (aka zap).
handleCaughtException :: Exception -> IO ()
handleCaughtException = \case
  RuntimeException _ _ _ vars xCtx -> clearBuffers (mapMaybe (ctxLookup xCtx) (Set.toList vars))
  _ -> pure ()

-- | Clear the buffers of all variables stored in the exception that are present in its value context (aka zap).
-- Additionally, all values in the payload of the exception are also zapped. Propagate the exception to crash
-- the program.
handleUncaughtException :: Exception -> IO a
handleUncaughtException = \case
  exn@(RuntimeException _ _ vals vars xCtx) -> clearBuffers (vals ++ mapMaybe (ctxLookup xCtx) (Set.toList vars)) >> E.throwIO exn
  exn -> E.throwIO exn

zap :: Value -> IO ()
zap = \case
  (VCons _ vals) -> mapM_ zap vals
  (VException _ vals) -> mapM_ zap vals
  (VIO ioval) -> ioval >>= \val -> zap val
  c@(VChan (r, w, Lin{})) -> do -- no effect on shared channels
    atomically (writeTQueue w VZap)
    buffer <- atomically (buffer r)
    mapM_ zap buffer
    where
      buffer r = do
        mval <- tryReadTQueue r
        case mval of
          Nothing -> pure []
          Just val -> (val :) <$> buffer r
  (VPack _ val) -> zap val
  _ -> pure ()

-- | Raise 'SessionCancelledException' with the given value context if the given value was VZap,
-- a special warning value sent by the 'cancel' built-in function. Otherwise, returns
-- the value.
raiseOnZap :: Value -> IO Value
raiseOnZap = \case
  VZap -> E.throwIO (RuntimeException nullSpan "SessionCancelledException" [] Set.empty Map.empty)
  v -> pure v

-- | Clear the buffers of all linear sessions in the given values, including the buffers
-- of linear sessions inside another buffer. No effect on any other values.
clearBuffers :: Traversable t => t Value -> IO ()
clearBuffers = mapM_ zap

makeException :: Located a => Source -> a -> String -> String
makeException src (getSpan -> s) msg =
  header "exception" s ++ "\n" ++ msg ++ "\n" ++ snippet src s False

-- | Report a failure at the top of a forked thread. Blocking indefinitely is the
-- deadlock detector's view of a program winding down, not a diagnostic of its own.
reportThreadFailure :: Maybe FilePath -> Source -> E.SomeException -> IO ()
reportThreadFailure path src e = case E.fromException e of
  Just (BlockedIndefinitely _ _) -> pure ()
  Just exc                       -> printException src exc
  Nothing
    | Just (_ :: ExitCode)         <- E.fromException e -> pure ()
    | Just (_ :: E.AsyncException) <- E.fromException e -> pure ()
    | otherwise                                         -> reportBug path e

-- | Report a runtime exception against the source, in the same format as a
-- compile-time error (span header, message and source snippet).
printException :: Source -> Exception -> IO ()
printException src e = reportOn stderr (makeException src e (message e))
  where 
  reportOn h report = do
    hSetBuffering h (BlockBuffering Nothing)
    hPutStrLn h report
    hFlush h
