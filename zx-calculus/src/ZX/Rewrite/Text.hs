-- | Rewrites as commands, such as @fuse e3@.
module ZX.Rewrite.Text 
  ( renderRewrite, parseRewrite, describeRewrite, sentence, touched
  , ruleHelp, ruleParsers, rulesP, renderStep, nodeId, edgeId
  ) where

import Data.Char (toLower)
import Data.List (intercalate)
import qualified Data.Map.Strict as M
import Text.Parsec
import ZX.Diagram
import ZX.Parse
import ZX.Phase
import ZX.Render.Text (renderNode)
import ZX.Rewrite

-- | 'parseRewrite' reads this back unchanged.
renderRewrite :: Rewrite -> String
renderRewrite r = case r of
  Fuse e             -> "fuse " ++ show e
  Unfuse n es p      -> unwords ("unfuse" : show n : map show es ++ [show p])
  RemoveIdentity n   -> "unid " ++ show n
  InsertIdentity e c -> "id " ++ show e ++ " " ++ map toLower (show c)
  RemoveLoop e       -> "loop " ++ show e
  ColourChange n     -> "colour " ++ show n
  PiCopy n e         -> "pi " ++ show n ++ " " ++ show e
  CopyState e        -> "copy " ++ show e
  Bialgebra e        -> "bialg " ++ show e
  Hopf e f           -> "hopf " ++ show e ++ " " ++ show f
  GatherBialgebra ns -> unwords ("unbialg" : map show ns)
  GatherPi n e       -> "unpi " ++ show n ++ " " ++ show e
  GatherStates ns    -> unwords ("uncopy" : map show ns)
  AddPair a b        -> "unhopf " ++ show a ++ " " ++ show b

-- | Usage and meaning of each rule.
ruleHelp :: [(String, String)]
ruleHelp =
  [ ("fuse e3", "merge two spiders of one colour along a plain edge")
  , ("unfuse n2 e1 e4 pi/4", "split off a spider with these edges and this phase")
  , ("unid n2", "remove a phase-0 spider with two legs")
  , ("id e3 z", "put a phase-0 z or x spider on an edge")
  , ("loop e5", "remove a self-loop")
  , ("colour n2", "swap Z and X, toggling the Hadamard on each leg")
  , ("pi n2 e3", "push pi spider n2 along e3, through the next spider")
  , ("copy e3", "copy a one-legged 0 or pi spider through the other colour")
  , ("bialg e3", "bialgebra on a Z and an X of phase 0")
  , ("hopf e2 e5", "remove two parallel edges between a Z and an X")
  , ("unbialg n1 n2 n3 n4", "reverse bialgebra: every Z joined to every X")
  , ("unpi n2 e3", "take pi off all other legs of n2 and put one on e3")
  , ("uncopy n1 n2", "gather equal one-legged 0 or pi spiders into one")
  , ("unhopf n1 n2", "join a Z and an X with two edges") ]

parseRewrite :: String -> Either String Rewrite
parseRewrite = runParse (rule <* eof) ()

rule :: Parser u Rewrite
rule = do
  name <- word <?> "rule"
  M.findWithDefault (unexpected ("rule \"" ++ name ++ "\"")) name ruleParsers

-- | One step: rules split by semicolons, which are done and undone together.
rulesP :: Parser u [Rewrite]
rulesP = sepEndBy1 rule (symbol ';')

renderStep :: [Rewrite] -> String
renderStep = intercalate "; " . map renderRewrite

-- | What follows each rule's name.
ruleParsers :: M.Map String (Parser u Rewrite)
ruleParsers = M.fromList
  [ ("fuse", Fuse <$> edgeId)
  , ("unfuse", Unfuse <$> nodeId <*> many edgeId <*> (phase <$> option mempty angle))
  , ("unid", RemoveIdentity <$> nodeId)
  , ("id", InsertIdentity <$> edgeId <*> colour)
  , ("loop", RemoveLoop <$> edgeId)
  , ("colour", ColourChange <$> nodeId), ("color", ColourChange <$> nodeId)
  , ("pi", PiCopy <$> nodeId <*> edgeId)
  , ("copy", CopyState <$> edgeId)
  , ("bialg", Bialgebra <$> edgeId), ("bialgebra", Bialgebra <$> edgeId)
  , ("hopf", Hopf <$> edgeId <*> edgeId)
  , ("unbialg", GatherBialgebra <$> many1 nodeId)
  , ("unpi", GatherPi <$> nodeId <*> edgeId)
  , ("uncopy", GatherStates <$> many1 nodeId)
  , ("unhopf", AddPair <$> nodeId <*> nodeId) ]
  where colour = lexeme (Z <$ oneOf "zZ" <|> X <$ oneOf "xX") <?> "z or x"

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
  Fuse e             -> "fuse " ++ both ++ " (" ++ show e ++ ")"
  Unfuse n es p      -> "split " ++ unwords (map show es) ++ " and phase " ++ show p ++ " off " ++ show n
  RemoveIdentity n   -> "remove " ++ show n
  InsertIdentity e c -> "put a " ++ show c ++ " spider on " ++ show e
  RemoveLoop e       -> "remove the loop " ++ show e
  ColourChange n     -> "change the colour of " ++ show n
  PiCopy n e         -> "push " ++ show n ++ " along " ++ show e
  CopyState e        -> "copy the state along " ++ show e
  Bialgebra e        -> "use bialgebra on " ++ both ++ " (" ++ show e ++ ")"
  Hopf e f           -> "cut the edges " ++ show e ++ " and " ++ show f ++ " (Hopf)"
  GatherBialgebra ns -> "use bialgebra in reverse on " ++ unwords (map show ns)
  GatherPi n e       -> "gather the pi spiders around " ++ show n ++ " onto " ++ show e
  GatherStates ns    -> "gather the states " ++ unwords (map show ns)
  AddPair _ _        -> "join " ++ both ++ " with two edges"
  where both = intercalate " and " (map show (touched d r))

-- | The nodes that a rewrite acts on.
touched :: Diagram -> Rewrite -> [NodeId]
touched d r = case r of
  Fuse e -> ends e; RemoveLoop e -> ends e; CopyState e -> ends e
  Bialgebra e -> ends e; InsertIdentity e _ -> ends e; Hopf e _ -> ends e
  Unfuse n _ _ -> [n]; RemoveIdentity n -> [n]; ColourChange n -> [n]
  PiCopy n e -> n : filter (/= n) (ends e)
  GatherBialgebra ns -> ns
  GatherPi n _ -> n : [m | (_, Edge a b _) <- incident n d, m <- [a, b], m /= n]
  GatherStates ns -> ns
  AddPair a b -> [a, b]
  where
    ends e = case lookupEdge e d of
      Just (Edge a b _) | a == b    -> [a]
                        | otherwise -> [a, b]
      Nothing -> []
