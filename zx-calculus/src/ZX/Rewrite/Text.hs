-- | Rewrites as commands, such as @fuse e3@.
module ZX.Rewrite.Text 
  ( renderRewrite, parseRewrite, describeRewrite, sentence, touched
  , ruleHelp, actionHelp, ruleParsers, oneRewrite, rulesP, renderStep, nodeId, edgeId
  ) where

import Data.Char (toLower)
import Data.List (intercalate)
import qualified Data.Map.Strict as M
import Text.Parsec
import ZX.Diagram
import ZX.Parse
import ZX.Render.Text (renderNode)
import ZX.Rewrite

-- | 'parseRewrite' reads this back unchanged.
renderRewrite :: Rewrite -> String
renderRewrite r = case r of
  Rule (Fuse e) -> "fuse " ++ show e
  Rule (Unfuse n es p) -> unwords ("unfuse" : show n : map show es ++ [show p])
  Rule (RemoveIdentity n) -> "unid " ++ show n
  Rule (InsertIdentity e c) -> "id " ++ show e ++ " " ++ map toLower (show c)
  Action (RemoveLoop e) -> "loop " ++ show e
  Rule (ColourChange n) -> "colour " ++ show n
  Rule (PiCopy n e) -> "pi " ++ show n ++ " " ++ show e
  Action (CopyState e) -> "copy " ++ show e
  Rule (Bialgebra e) -> "bialg " ++ show e
  Action (Hopf e f) -> "hopf " ++ show e ++ " " ++ show f
  Rule (GatherBialgebra ns) -> unwords ("unbialg" : map show ns)
  Rule (CopyZero e) -> "copy0 " ++ show e
  Rule (GatherZeros ns p) -> unwords ("uncopy0" : map show ns ++ [show p])
  Rule (Euler e c) -> "euler " ++ show e ++ " " ++ map toLower (show c)
  Rule (GatherEuler n) -> "uneuler " ++ show n
  Rule (RemoveScalar n) -> "scalar " ++ show n
  Action (SwapState n) -> "state " ++ show n
  Rule (GatherPi n e) -> "unpi " ++ show n ++ " " ++ show e
  Action (GatherStates ns) -> unwords ("uncopy" : map show ns)
  Action (AddPair a b) -> "unhopf " ++ show a ++ " " ++ show b

-- | Usage and meaning of each base rule, in the order of "ZX.Rules".
ruleHelp :: [(String, String)]
ruleHelp =
  [ ("fuse e3", "merge two spiders of one colour along a plain edge")
  , ("unfuse n2 e1 e4 pi/4", "split off a spider with these edges and this phase")
  , ("unid n2", "remove a phase-0 spider with two legs")
  , ("id e3 z", "put a phase-0 z or x spider on an edge")
  , ("colour n2", "swap Z and X, toggling the Hadamard on each leg")
  , ("copy0 e3", "copy a one-legged phase-0 spider through the other colour")
  , ("uncopy0 n1 n2 pi/4", "gather such spiders onto a spider with this phase")
  , ("bialg e3", "bialgebra on a Z and an X of phase 0")
  , ("unbialg n1 n2 n3 n4", "reverse bialgebra: every Z joined to every X")
  , ("pi n2 e3", "push pi spider n2 along e3, through the next spider")
  , ("unpi n2 e3", "take pi off all other legs of n2 and put one on e3")
  , ("euler e3 z", "open a Hadamard edge into three pi/2 spiders, z or x outside")
  , ("uneuler n2", "close n2 and its two neighbours into a Hadamard edge")
  , ("scalar n2", "turn a spider without legs into a number") ]

-- | The same for the actions in "ZX.Actions".
actionHelp :: [(String, String)]
actionHelp =
  [ ("hopf e2 e5", "remove two parallel edges between a Z and an X")
  , ("unhopf n1 n2", "join a Z and an X with two edges")
  , ("loop e5", "remove a self-loop")
  , ("copy e3", "copy a one-legged 0 or pi spider through the other colour")
  , ("uncopy n1 n2", "gather equal one-legged 0 or pi spiders into one")
  , ("state n2", "write a one-legged pi/2 or -pi/2 spider in the other colour") ]

parseRewrite :: String -> Either String Rewrite
parseRewrite = runParse (oneRewrite <* eof) ()

oneRewrite :: Parser u Rewrite
oneRewrite = do
  name <- word <?> "rule"
  M.findWithDefault (unexpected ("rule \"" ++ name ++ "\"")) name ruleParsers

-- | One step: rules split by semicolons, which are done and undone together.
rulesP :: Parser u [Rewrite]
rulesP = sepEndBy1 oneRewrite (symbol ';')

renderStep :: [Rewrite] -> String
renderStep = intercalate "; " . map renderRewrite

-- | What follows each rule's name.
ruleParsers :: M.Map String (Parser u Rewrite)
ruleParsers = M.union (fmap Rule <$> base) (fmap Action <$> composite)
  where
    base = M.fromList
      [ ("fuse", Fuse <$> edgeId)
      , ("unfuse", Unfuse <$> nodeId <*> many (try edgeId) <*> option mempty phaseText)
      , ("unid", RemoveIdentity <$> nodeId)
      , ("id", InsertIdentity <$> edgeId <*> colour)
      , ("colour", ColourChange <$> nodeId), ("color", ColourChange <$> nodeId)
      , ("copy0", CopyZero <$> edgeId)
      , ("uncopy0", GatherZeros <$> many1 (try nodeId) <*> option mempty phaseText)
      , ("bialg", Bialgebra <$> edgeId), ("bialgebra", Bialgebra <$> edgeId)
      , ("unbialg", GatherBialgebra <$> many1 nodeId)
      , ("pi", PiCopy <$> nodeId <*> edgeId)
      , ("unpi", GatherPi <$> nodeId <*> edgeId)
      , ("euler", Euler <$> edgeId <*> colour)
      , ("uneuler", GatherEuler <$> nodeId)
      , ("scalar", RemoveScalar <$> nodeId) ]
    composite = M.fromList
      [ ("hopf", Hopf <$> edgeId <*> edgeId)
      , ("unhopf", AddPair <$> nodeId <*> nodeId)
      , ("loop", RemoveLoop <$> edgeId)
      , ("copy", CopyState <$> edgeId)
      , ("uncopy", GatherStates <$> many1 nodeId)
      , ("state", SwapState <$> nodeId) ]
    colour = lexeme (Z <$ oneOf "zZ" <|> X <$ oneOf "xX") <?> "z or x"

nodeId :: Parser u NodeId
nodeId = mkNodeId <$> (oneOf "nN" *> natural) <?> "node such as n3"

edgeId :: Parser u EdgeId
edgeId = mkEdgeId <$> (oneOf "eE" *> natural) <?> "edge such as e3"

-- | What a rewrite would act on, such as @Z(0) n2, Z(pi) n4@.
describeRewrite :: Diagram -> Rewrite -> String
describeRewrite d = intercalate ", " . map node . touched d
  where node n = maybe "" renderNode (lookupNode n d) ++ " " ++ show n

-- | A rewrite in words, such as @fuse n2 and n4 (e3)@.
sentence :: Diagram -> Rewrite -> String
sentence d r = case r of
  Rule (Fuse e) -> "fuse " ++ both ++ " (" ++ show e ++ ")"
  Rule (Unfuse n es p) -> "split " ++ unwords (map show es) ++ " and phase " ++ show p ++ " off " ++ show n
  Rule (RemoveIdentity n) -> "remove " ++ show n
  Rule (InsertIdentity e c) -> "put a " ++ show c ++ " spider on " ++ show e
  Action (RemoveLoop e) -> "remove the loop " ++ show e
  Rule (ColourChange n) -> "change the colour of " ++ show n
  Rule (PiCopy n e) -> "push " ++ show n ++ " along " ++ show e
  Action (CopyState e) -> "copy the state along " ++ show e
  Rule (Bialgebra e) -> "use bialgebra on " ++ both ++ " (" ++ show e ++ ")"
  Action (Hopf e f) -> "cut the edges " ++ show e ++ " and " ++ show f ++ " (Hopf)"
  Rule (GatherBialgebra ns) -> "use bialgebra in reverse on " ++ unwords (map show ns)
  Rule (CopyZero e) -> "copy the phase-0 state along " ++ show e
  Rule (GatherZeros ns p) -> "gather the phase-0 states " ++ unwords (map show ns) ++ " onto phase " ++ show p
  Rule (Euler e c) -> "open the Hadamard " ++ show e ++ " into " ++ (if c == Z then "Z X Z" else "X Z X")
  Rule (GatherEuler n) -> "close the three pi/2 spiders around " ++ show n ++ " into a Hadamard"
  Rule (RemoveScalar n) -> "turn " ++ show n ++ " into a number"
  Action (SwapState n) -> "write the state " ++ show n ++ " in the other colour"
  Rule (GatherPi n e) -> "gather the pi spiders around " ++ show n ++ " onto " ++ show e
  Action (GatherStates ns) -> "gather the states " ++ unwords (map show ns)
  Action (AddPair _ _) -> "join " ++ both ++ " with two edges"
  where both = intercalate " and " (map show (touched d r))

-- | The nodes that a rewrite acts on.
touched :: Diagram -> Rewrite -> [NodeId]
touched d r = case r of
  Rule (Fuse e) -> ends e; Action (RemoveLoop e) -> ends e; Action (CopyState e) -> ends e
  Rule (Bialgebra e) -> ends e; Rule (InsertIdentity e _) -> ends e; Action (Hopf e _) -> ends e
  Rule (Unfuse n _ _) -> [n]; Rule (RemoveIdentity n) -> [n]; Rule (ColourChange n) -> [n]
  Rule (PiCopy n e) -> n : filter (/= n) (ends e)
  Rule (GatherBialgebra ns) -> ns
  Rule (GatherPi n _) -> n : around n
  Action (GatherStates ns) -> ns
  Rule (CopyZero e) -> ends e; Rule (GatherZeros ns _) -> ns; Rule (Euler e _) -> ends e
  Rule (GatherEuler n) -> n : around n; Rule (RemoveScalar n) -> [n]; Action (SwapState n) -> [n]
  Action (AddPair a b) -> [a, b]
  where
    around n = [m | (_, Edge a b _) <- incident n d, m <- [a, b], m /= n]
    ends e = case lookupEdge e d of
      Just (Edge a b _) | a == b    -> [a]
                        | otherwise -> [a, b]
      Nothing -> []
