-- | Defined symbols that occur below the root of a left-hand side
-- (constructor-like symbols) are matched like constructors. Matching such a
-- symbol releases the potential of its parameters, so its declarations must
-- form a constructor family: a return annotation of zero forces zero
-- parameters. Without this restriction a term @g(t)@ typed at annotation zero
-- can be shared arbitrarily often and every copy releases the potential of
-- @t@ when it is matched, which yields unsound bounds.
--
-- The restriction is imposed by adding, for every signature instance of a
-- constructor-like symbol, a constructor-flagged copy whose return and
-- parameter annotations equal those of the instance. The constraint solver
-- ties every constructor-flagged signature to the family of its symbol.
module Data.Rewriting.ARA.ByInferenceRules.Analyzer.ConstructorLike
    ( constructorLikeSymbols
    , addConstructorLikeFamilies
    ) where

import           Data.Rewriting.ARA.ByInferenceRules.AnalyzerCondition
import           Data.Rewriting.ARA.ByInferenceRules.HelperFunctions
import           Data.Rewriting.ARA.ByInferenceRules.Operator
import           Data.Rewriting.ARA.ByInferenceRules.Prove
import           Data.Rewriting.Typed.Problem
import           Data.Rewriting.Typed.Rule
import           Data.Rewriting.Typed.Signature

import           Data.Maybe                                     (fromMaybe)
import qualified Data.Set                                       as Set

-- | @constructorLikeSymbols rls@ returns the function symbols occurring below
-- the root of a left-hand side of @rls@. Constructors are included; callers
-- filter them by their signature flag.
constructorLikeSymbols :: Ord f => [Rule f v] -> Set.Set f
constructorLikeSymbols rls =
  Set.fromList [ g | Rule (Fun _ ch) _ <- rls, t <- ch, g <- termFuns t ]
  where termFuns (Var _)     = []
        termFuns (Fun g ch') = g : concatMap termFuns ch'

-- | @addConstructorLikeFamilies prv@ adds a constructor-flagged copy of every
-- non-constructor signature instance (cost-free or not) whose symbol occurs
-- below the root of a left-hand side, together with conditions equating the
-- return and parameter annotations of copy and instance. The cost of the copy
-- stays unconstrained: a match below the root releases no cost.
addConstructorLikeFamilies :: Ord f => Prove f v f dt dt f -> Prove f v f dt dt f
addConstructorLikeFamilies prv
  | Set.null cl = prv
  | otherwise =
    prv { signatureMap = aSigs ++ map fst aShadows
        , costFreeSigs = cfSigs ++ map fst cfShadows
        , conditions = conds { dtConditions = dtConditions conds ++
                                              concatMap snd (aShadows ++ cfShadows) }
        }
  where cl = constructorLikeSymbols (allRules (rules (problem prv)))
        aSigs = signatureMap prv
        cfSigs = costFreeSigs prv
        conds = conditions prv
        aShadows = shadows False aSigs (repeat Nothing)
        -- Consecutive cost-free signatures sharing a group number form one
        -- group, so every cost-free copy gets a group number of its own.
        cfShadows = shadows True cfSigs (map Just [maximum (-1 : map snd3 cfSigs) + 1 ..])

        isConstructorLike (Signature (n,_,isCtr,_) _ _) = not isCtr && n `Set.member` cl

        shadows isCf sigs grps =
          zipWith3 (shadow isCf) [length sigs ..] grps
          [ (nr, s) | (nr, s@(sig,_,_)) <- zip [0..] sigs, isConstructorLike sig ]

        shadow isCf nrNew mGrp (nr, (Signature (n,k,_,cf) lhs' rhs', grp, _)) =
          ( (Signature (n,k,True,cf) lhs' rhs', fromMaybe grp mGrp, "constructor-like family")
          , ([sigRefRet isCf "" nrNew], Eq, [sigRefRet isCf "" nr]) :
            map (\i -> ([sigRefParam isCf "" nrNew i], Eq, [sigRefParam isCf "" nr i]))
            [0 .. length lhs' - 1])
