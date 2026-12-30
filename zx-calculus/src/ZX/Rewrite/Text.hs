-- | Rewrites as commands, such as @fuse e3@.
module ZX.Rewrite.Text 
  ( renderRewrite, parseRewrite, describeRewrite
  , ruleHelp, ruleParsers, nodeId, edgeId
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
  , ("hopf e2 e5", "remove two parallel edges between a Z and an X") ]

parseRewrite :: String -> Either String Rewrite
parseRewrite = runParse (rule <* eof) ()
  where rule = do
          name <- word <?> "rule"
          M.findWithDefault (unexpected ("rule \"" ++ name ++ "\"")) name ruleParsers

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
  , ("hopf", Hopf <$> edgeId <*> edgeId) ]
  where colour = lexeme (Z <$ oneOf "zZ" <|> X <$ oneOf "xX") <?> "z or x"

nodeId :: Parser u NodeId
nodeId = mkNodeId <$> (oneOf "nN" *> natural) <?> "node such as n3"

edgeId :: Parser u EdgeId
edgeId = mkEdgeId <$> (oneOf "eE" *> natural) <?> "edge such as e3"

-- | What a rewrite would act on, such as @Z(0) n2, Z(pi) n4@.
describeRewrite :: Diagram -> Rewrite -> String
describeRewrite d r = intercalate ", " (map node (touched r))
  where
    node n = maybe "" renderNode (lookupNode n d) ++ " " ++ show n
    ends e = case lookupEdge e d of
      Just (Edge a b _) | a == b    -> [a]
                        | otherwise -> [a, b]
      Nothing -> []
    touched x = case x of
      Fuse e -> ends e; RemoveLoop e -> ends e; CopyState e -> ends e
      Bialgebra e -> ends e; InsertIdentity e _ -> ends e; Hopf e _ -> ends e
      Unfuse n _ _ -> [n]; RemoveIdentity n -> [n]; ColourChange n -> [n]
      PiCopy n e -> n : filter (/= n) (ends e)
