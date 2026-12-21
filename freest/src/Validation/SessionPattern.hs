{- |
Module      :  Validation.SessionPattern
Copyright   :  © The FreeST Team
Maintainer  :  freest-lang@listas.ciencias.ulisboa.pt

This module looks for invalid patterns in function or case declarations.
-}

module Validation.SessionPattern ( checkNoVarsInSessionPatterns ) where

import Syntax.Base ( Identifier, Level(..), Located(getSpan), Span )
import Syntax.Expression qualified as E
import Syntax.Declarations qualified as D
import Syntax.Kind qualified as K
import UI.Error ( Error(..) )
import Validation.Base ( Validation, ValidationState(..), runValidation, emptyValidationState )
import Validation.Typing ( subexception )

import Compiler.Bug ( internalError )

import Control.Monad.State ( modify )
import Data.Function ( on )
import Data.List qualified as List
import Data.Map qualified as Map
import Data.Maybe ( mapMaybe )

-- | Walk every 'Case' expression in the module's definitions and emit a
-- 'MixedSessionVarPats' error whenever a group from 'groupBySession' contains
-- a variable pattern.
checkNoVarsInSessionPatterns :: D.KindedExceptionDecls -> [E.KindedLetDecl] -> Validation ()
checkNoVarsInSessionPatterns xdecls defs =
  modify $ \s -> s{errors = errors s ++ concatMap (collectInLetDecl xdecls) defs}

collectInLetDecl :: D.KindedExceptionDecls -> E.KindedLetDecl -> [Error]
collectInLetDecl xdecls = \case
  E.ValDef _ r      -> collectInRHS xdecls r
  E.FnDef _ clauses -> collectInFnClauses xdecls (map fst clauses)
                    ++ concatMap (collectInRHS xdecls . snd) clauses
  E.TypeSig{}       -> []
  E.Mutual ds       -> concatMap (collectInLetDecl xdecls) ds

-- | For each parameter position across a function's clauses, gather the
-- patterns and recursively check for variable/session mixes.
collectInFnClauses :: D.KindedExceptionDecls -> [[Level E.KindedPat v m]] -> [Error]
collectInFnClauses xdecls = concatMap (checkPatColumn xdecls Nothing . expPats) . List.transpose
  where
    expPats col = [p | ExpLevel p <- col]

collectInRHS :: D.KindedExceptionDecls -> E.KindedRHS -> [Error]
collectInRHS xdecls = \case
  E.UnguardedRHS e w -> collectInExp xdecls e ++ collectInWhere w
  E.GuardedRHS gs w  -> concatMap (\(g, e) -> collectInExp xdecls g ++ collectInExp xdecls e) gs
                     ++ collectInWhere w
  where
    collectInWhere = maybe [] (concatMap (collectInLetDecl xdecls))

collectInExp :: D.KindedExceptionDecls -> E.KindedExp -> [Error]
collectInExp xdecls = \case
  E.App _ e args   -> collectInExp xdecls e ++ concatMap (collectInArg xdecls) args
  E.Abs _ _ _ body -> collectInExp xdecls body
  E.Pack _ _ e     -> collectInExp xdecls e
  E.Asc _ e _      -> collectInExp xdecls e
  E.Let _ ds e     -> concatMap (collectInLetDecl xdecls) ds ++ collectInExp xdecls e
  E.Case s _ cs    ->
    checkPatColumn xdecls (Just s) (map fst cs) ++ concatMap (collectInRHS xdecls . snd) cs
  E.If _ a b c     -> collectInExp xdecls a ++ collectInExp xdecls b ++ collectInExp xdecls c
  E.Try s a _ b xs -> collectInExp xdecls a ++ collectInExp xdecls b ++
    checkPatColumn xdecls (Just s) (map fst xs) ++ concatMap (collectInRHS xdecls . snd) xs
  E.Raise _ e      -> collectInExp xdecls e
  E.List _ es      -> concatMap (collectInExp xdecls) es
  E.SectionL _ e _   -> collectInExp xdecls e
  E.SectionR _ _ _ e -> collectInExp xdecls e
  _                -> []

collectInArg :: D.KindedExceptionDecls -> Level E.KindedExp t m -> [Error]
collectInArg xdecls = \case
  ExpLevel e -> collectInExp xdecls e
  _          -> []

-- | Recursively check a column of patterns (i.e., the patterns at a single
-- position across several clauses or case branches) for a mix of session and
-- variable patterns. If a clause has a WildPat, check if another clause has
-- session patterns in that position. For exception patterns, group them according
-- to their hierarchy and, for each hierarchy, follow the same process in the payload
-- they have in common and check for session patterns in the remaining payload.
-- Finally, for each set of structurally-compatible patterns in the column, recurse into
-- their corresponding sub-pattern columns.
--
-- The optional @topSpan@ overrides the location used for a mix detected at
-- this level (useful so a top-level case error points at the @case@ keyword
-- rather than at the first branch's pattern).
checkPatColumn :: D.KindedExceptionDecls -> Maybe Span -> [E.KindedPat] -> [Error]
checkPatColumn xdecls topSpan col = topErr ++ errorsOnXSubPats ++ errorsFromWild ++
  concatMap (checkPatColumn xdecls Nothing) subColumns
  where
    groups = groupBySession col
    topErr = case filter isMixedPat groups of
      []      -> []
      (g : _) -> [MixedSessionVarPats spn (head (filter isSessionPat g)) (head (filter isVar g))]
        where
          spn = case topSpan of
            Just s -> s
            Nothing -> case col of
              p : _ -> getSpan p
              []    -> internalError "an empty column cannot contain a mix"
    (xPats, otherPats) = List.partition isXPat col
    -- Same exception hierarchy groups: each hierarchy contains exceptions where the
    -- start of their payload is the same for all, so they cannot have mixed session pats,
    -- and the rest varies based on their declaration, so they cannot have session pats at all.
    xGroups = groupByHierarchy xdecls xPats
    errorsOnXSubPats = concatMap (checkXPatColumn xdecls) xGroups
    -- No session patterns can be allowed if one of the clauses is a WildPat
    errorsFromWild = if containsWildPat col then checkIllegalSessionPatsColumn IllegalSessionPatWildPat col else []
    -- Same-shape groups: ChoicePats with the same multiplicity and identifier,
    -- DConsPats with the same identifier, plus each non-Choice/DCons constructor.
    sameShape  = List.groupBy ((==) `on` shapeKey)
               . List.sortOn shapeKey
               . filter (not . null . subPats)
               $ otherPats
    subColumns = concatMap (List.transpose . map subPats) sameShape

checkXPatColumn :: D.KindedExceptionDecls -> [E.KindedPat] -> [Error]
checkXPatColumn xdecls pats = errorsSame ++ errorsDiff
  where
    subRows = map subPats pats
    minCols = minimum (map length subRows)
    (sameStructure, diffStructure) = unzip (map (splitAt minCols) subRows)
    -- Add errors for mixed variable/session patterns in the common exception payload structure of the columns
    errorsSame = concatMap (checkPatColumn xdecls Nothing) (List.transpose sameStructure)
    -- Add errors for each session pat in the different exception payload structure of the columns
    errorsDiff = concatMap (checkIllegalSessionPatsColumn IllegalSessionPatException) diffStructure

checkIllegalSessionPatsColumn :: (Span -> E.KindedPat -> Error) -> [E.KindedPat] -> [Error]
checkIllegalSessionPatsColumn err = concatMap (map (\sessionPat -> err (getSpan sessionPat) sessionPat) . getSessionPats)

-- | Immediate sub-patterns of a 'Pat'. Empty for leaves and variables.
-- 'AsPat' is transparent: @x\@p@ has the sub-patterns of @p@.
subPats :: E.KindedPat -> [E.KindedPat]
subPats = \case
  E.InPat _ _ p1 p2 -> [p1, p2]
  E.ChoicePat _ _ _ p -> [p]
  E.TypeInPat _ _ p -> [p]
  E.PackPat _ _ p   -> [p]
  E.DConsPat _ _ ps -> ps
  E.XPat _ _ ps     -> ps
  E.AsPat _ _ p     -> subPats p
  _                 -> []

-- | A key identifying patterns with the same outer shape, so they have
-- comparable sub-positions. 'AsPat' is transparent: @x\@p@ shares its key
-- with @p@.
data ShapeKey
  = LinInShape
  | UnInShape
  | LinChoiceShape Identifier
  | UnChoiceShape Identifier
  | TypeInShape
  | DConsShape Identifier
  | XShape Identifier
  | PackShape
  | LeafShape
  deriving (Eq, Ord)

shapeKey :: E.KindedPat -> ShapeKey
shapeKey = \case
  E.InPat _ m _ _   -> if K.isUn m then UnInShape else LinInShape
  E.ChoicePat _ m i _ -> (if K.isUn m then UnChoiceShape else LinChoiceShape) i
  E.TypeInPat{}     -> TypeInShape
  E.DConsPat _ i _  -> DConsShape i
  E.XPat _ i _      -> XShape i
  E.PackPat{}       -> PackShape
  E.AsPat _ _ p     -> shapeKey p
  _                 -> LeafShape

groupBySession :: [E.KindedPat] -> [[E.KindedPat]]
groupBySession pats = choiceGroups ++ otherSessionGroup
  where
    -- Choice patterns, non-Choice session patterns, variables.
    -- Other patterns (data constructors, literals, ...) are ignored.
    (choices, nonChoiceSessions, vars) = partition3 pats
    -- Choice patterns grouped by multiplicity and identifier, plus all variables.
    choiceGroups      = map (++ vars)
                      . List.groupBy ((==) `on` shapeKey)
                      . List.sortOn shapeKey
                      $ choices
    -- Non-Choice session patterns plus all variables.
    otherSessionGroup = nonEmpty (nonChoiceSessions ++ vars)
    -- Split into (Choices, non-Choice sessions, variables); drop the rest.
    partition3 :: [E.KindedPat] -> ([E.KindedPat], [E.KindedPat], [E.KindedPat])
    partition3 = foldr step ([], [], [])
      where
        step p (cs, ns, vs)
          | isChoicePat p  = (p : cs, ns, vs)
          | isSessionPat p = (cs, p : ns, vs)
          | isVar p        = (cs, ns, p : vs)
          | otherwise      = (cs, ns, vs)

    nonEmpty :: [a] -> [[a]]
    nonEmpty xs = [xs | not (null xs)]

groupByHierarchy :: D.KindedExceptionDecls -> [E.KindedPat] -> [[E.KindedPat]]
groupByHierarchy xdecls = foldr step []
  where
    -- Insert this exception in the list of exceptions following subexception order
    -- if it belongs to this hierarchy. Return the updated (or not) list and a bool
    -- indicating if this exception was inserted (and thus belongs to the hierarchy).
    insertXPat :: E.KindedPat -> [E.KindedPat] -> ([E.KindedPat], Bool)
    insertXPat pat@E.XPat{} [] = ([pat], True)
    insertXPat pat@(E.XPat _ i1 _) (p@(E.XPat _ i2 _) : ps)
      | subexception xdecls i1 i2 = (pat : p : ps, True)
      | subexception xdecls i2 i1 = (p : fst (insertXPat pat ps), True)
      | otherwise = (p : ps, False)

    -- Return a new hierarchy starting with the given exception and continuing with
    -- the superexceptions contained in the given list, if any, in subexception order.
    -- If this exception is not a subexception of any exception in this hierarchy, an
    -- empty list is returned.
    -- Assumes this exception does not belong to the given hierarchy.
    getSubHierarchy :: E.KindedPat -> [E.KindedPat] -> [E.KindedPat]
    getSubHierarchy pat@E.XPat{} [] = []
    getSubHierarchy pat@(E.XPat _ i1 _) (p@(E.XPat _ i2 _) : ps)
      | subexception xdecls i1 i2 = pat : p : ps
      | otherwise = getSubHierarchy pat ps -- not related to this exception

    -- Insert this exception in all hierarchies where it belongs, in subexception order.
    -- When it does not belong to a hierarchy but to a sub-hierarchy, this sub-hierarchy
    -- is added with this exception (e.g. X1 <: X3 and X2 <: X3 - inserting X1 in [[X2, X3]]
    -- returns [[X1, X3], [X2, X3]] since X1 belongs to sub-hierarchy [X3]).
    -- If it does not belong to any hierarchy or sub-hierarchy, a new singleton hierarchy
    -- is created with this exception.
    step :: E.KindedPat -> [[E.KindedPat]] -> [[E.KindedPat]]
    step p@E.XPat{} groups = if pWasAdded then groupsWithP else [p] : groups
      where
        (groupsWithP, pWasAdded) = foldr (\group (groups, added) ->
            let (groupWithP, addedNow) = insertXPat p group
            in if addedNow then (groupWithP : groups, True)
               else let subGroup = getSubHierarchy p groupWithP
                    in if not (null subGroup) then (subGroup : groupWithP : groups, True)
                       else (groupWithP : groups, added))
          ([], False) groups
    step (E.AsPat _ _ p) groups = step p groups
    step _ groups = groups

containsVarPat, containsSessionPat, containsWildPat, isMixedPat :: [E.KindedPat] -> Bool
containsVarPat = any isVar
containsSessionPat = any isSessionPat
containsWildPat = any isWildPat
isMixedPat g = containsVarPat g && containsSessionPat g

-- | 'AsPat' is transparent in all five predicates: @x\@p@ is classified by @p@.
isSessionPat, isChoicePat, isVar, isXPat, isWildPat :: E.KindedPat -> Bool

isSessionPat (E.AsPat _ _ p) = isSessionPat p
isSessionPat E.WaitPat{}     = True
isSessionPat E.InPat{}       = True
isSessionPat E.ChoicePat{}   = True
isSessionPat E.TypeInPat{}   = True
isSessionPat _               = False

isChoicePat (E.AsPat _ _ p) = isChoicePat p
isChoicePat E.ChoicePat{}   = True
isChoicePat _               = False

isVar (E.AsPat _ _ p) = isVar p
isVar E.VarPat{}      = True
isVar E.WildPat{}     = True
isVar _               = False

isXPat (E.AsPat _ _ p) = isXPat p
isXPat E.XPat{} = True
isXPat _ = False

isWildPat (E.AsPat _ _ p) = isWildPat p
isWildPat E.WildPat{} = True
isWildPat _ = False

getSessionPats :: E.KindedPat -> [E.KindedPat]
getSessionPats p = if isSessionPat p then [p] else concatMap getSessionPats (subPats p)
