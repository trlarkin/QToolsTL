-- | Everything that can be done to a diagram: a base rule from "ZX.Rules", or
-- an action from "ZX.Actions" made of base rules.
module ZX.Rewrite
  ( Rewrite (..), Rule (..), Action (..), RuleError (..)
  , apply, baseRules, validRewrites
  ) where

import Control.Monad (foldM)
import Data.Either (isRight)
import ZX.Actions
import ZX.Diagram
import ZX.Phase
import ZX.Rules

data Rewrite = Rule Rule | Action Action deriving (Eq, Ord, Show)

-- | An action is applied one base rule at a time.
apply :: Rewrite -> Diagram -> Either RuleError Diagram
apply r d = baseRules r d >>= foldM (flip applyRule) d

-- | The base rules that a rewrite stands for on this diagram.
baseRules :: Rewrite -> Diagram -> Either RuleError [Rule]
baseRules r d = case r of
  Rule x   -> Right [x]
  Action x -> derive x d

-- | Everything that applies now, except what fits almost anywhere
-- ('InsertIdentity', 'Unfuse', 'Euler', 'AddPair') and the gathering rules,
-- which need a group to be picked out. "ZX.Interact" offers those. 'CopyZero'
-- is listed as 'CopyState', which includes it.
validRewrites :: Diagram -> [Rewrite]
validRewrites d = filter (\r -> isRight (apply r d)) candidates
  where
    es = map fst (edges d)
    spiders = [n | (n, Spider _ _) <- nodes d]
    quarter = phase (piTimes (1 / 2))
    candidates = concat
      [ map (Rule . Fuse) es, map (Action . RemoveLoop) [e | (e, Edge a b _) <- edges d, a == b]
      , map (Rule . RemoveIdentity) spiders
      , map (Rule . RemoveScalar) spiders
      , [ Action (Hopf e f) | (e, Edge a b _) <- edges d, (f, Edge a' b' _) <- incident a d
                            , e < f, (a', b') `elem` [(a, b), (b, a)] ]
      , [Rule (GatherEuler n) | (n, Spider _ p) <- nodes d, p == quarter]
      , map (Action . CopyState) es
      , [Rule (PiCopy n e) | n <- spiders, (e, _) <- incident n d]
      , map (Rule . Bialgebra) es
      , [Action (SwapState n) | n <- spiders, degree n d == 1]
      , map (Rule . ColourChange) spiders ]
