-- Ops.hs ---
--
-- Filename: Ops.hs
-- Description:
-- Author: Manuel Schneckenreither
-- Maintainer:
-- Created: Sun Aug 21 18:35:27 2016 (+0200)
-- Version:
-- Package-Requires: ()
-- Last-Updated:
--           By:
--     Update #: 36
-- URL:
-- Doc URL:
-- Keywords:
-- Compatibility:
--
--

-- Commentary:
--
--
--
--

-- Change Log:
--
--
--
--
--
--
--

-- Code:

module Data.Rewriting.ARA.ByInferenceRules.Graph.Ops
    ( analyzeReachability
    ) where

import           Data.Graph
import           Data.Rewriting.ARA.ByInferenceRules.HelperFunctions
import           Data.Rewriting.Typed.Datatype
import           Data.Rewriting.Typed.Problem
import           Data.Rewriting.Typed.Rule

import           Control.Arrow
import           Data.Array
import           Data.Function
import           Data.List
import           Data.Maybe
import qualified Data.Set                                            as S

import           Debug.Trace

-- | Assign every defined symbol the number of its strongly connected component in the call
-- graph. Defined symbols are all function symbols of the rules that are not constructors of a
-- datatype, so a defined symbol without rules (e.g. after usable-rules filtering) gets its own
-- component without outgoing edges instead of being left out.
analyzeReachability :: (Eq f, Ord f) => Problem f v s sDt dt f -> [(f, Integer)]
analyzeReachability prob =
  concat $ zipWith (\a b -> (map (\x -> (fst3 $ fromVert (fst x), b)) a)) (reverse reachGroups) [0 ..]
  where
    ruls = allRules (rules prob)
    fs = map (tail . filter (`S.member` defFuns) . funs) ruls
    getTopFun (Fun f _) = [f]
    getTopFun _         = []
    rootFuns = concatMap (getTopFun . lhs) ruls
    rootFunSet = S.fromList rootFuns
    ctrs = S.fromList [ cn | dt <- fromMaybe [] (datatypes prob), Constructor cn _ <- constructors dt ]
    defFuns = case datatypes prob of
      Nothing -> rootFunSet
      Just _  -> rootFunSet `S.union` S.fromList (concatMap (filter (`S.notMember` ctrs) . funs) ruls)
    ruleLessFuns = S.toList (defFuns `S.difference` rootFunSet)
    edgs =
      map (\((a, b, c):xs) -> (a, b, c ++ concatMap thd3 xs)) $
      groupBy ((==) `on` fst3) $ sortBy (compare `on` fst3) $
      zipWith (\a b -> (a, a, b)) rootFuns fs ++ map (\f -> (f, f, [])) ruleLessFuns
    (graph, fromVert, toVertM) = graphFromEdges edgs
    edgeConns = edges graph
    toVert = fromJust . toVertM
    reaches = map (toVert . fst3 &&& reachable graph . toVert . fst3) edgs
    reachSorts =
      sortBy
        (\a b ->
           if fst a `elem` snd b
             then GT
             else if fst b `elem` snd a
                    then LT
                    else compare (length $ snd b) (length $ snd a))
        reaches
    reachGroups = groupBy (\a b -> fst a `elem` snd b && fst b `elem` snd a) reachSorts


--
-- Ops.hs ends here
