-- | ZX diagrams, read-only. Make one with 'build' or with
-- "ZX.Circuit.Convert", and change it with "ZX.Rewrite".
module ZX.Diagram
  ( Diagram, NodeId, EdgeId, mkNodeId, mkEdgeId, nextNodeId
  , Node (..), Colour (..), Edge (..), EdgeKind (..)
  , build, checkDiagram
  , nodes, edges, scalar, lookupNode, lookupEdge, incident, degree
  , inputs, outputs, opposite
  ) where

import Control.Monad (forM_, unless, when)
import Data.List (sort)
import qualified Data.Map.Strict as M
import ZX.Diagram.Internal

-- | For reading ids from text. An id that is not in the diagram is harmless:
-- rules refuse it.
mkNodeId :: Int -> NodeId
mkNodeId = NodeId

mkEdgeId :: Int -> EdgeId
mkEdgeId = EdgeId

-- | The id that the next new node will get.
nextNodeId :: Diagram -> NodeId
nextNodeId = NodeId . nextNode

-- | Make a diagram with scalar 1. Edges name nodes by position in the list.
build :: [Node] -> [(Int, Int, EdgeKind)] -> Either String Diagram
build ns es = do
  forM_ es $ \(a, b, _) -> forM_ [a, b] $ \i ->
    when (i < 0 || i >= length ns) $ Left ("edge names missing node " ++ show i)
  let withNodes = foldl (\acc x -> snd (addNode x acc)) emptyDiagram ns
      d = foldl (\acc (a, b, k) -> addEdge (NodeId a) (NodeId b) k acc) withNodes es
  checkDiagram d
  pure d

-- | The invariants that every diagram satisfies.
checkDiagram :: Diagram -> Either String ()
checkDiagram d = do
  forM_ (edges d) $ \(e, Edge a b _) ->
    unless (M.member a (nodeMap d) && M.member b (nodeMap d)) $
      Left (show e ++ " has a missing end")
  positions "input" [i | (_, Input i) <- nodes d]
  positions "output" [i | (_, Output i) <- nodes d]
  forM_ (inputs d ++ outputs d) $ \n ->
    unless (degree n d == 1) $ Left ("boundary " ++ show n ++ " must have exactly one edge")
  where
    positions name is = unless (sort is == [0 .. length is - 1]) $
      Left (name ++ " positions must be 0, 1, 2, … without gaps or repeats")

nodes :: Diagram -> [(NodeId, Node)]
nodes = M.toList . nodeMap

edges :: Diagram -> [(EdgeId, Edge)]
edges = M.toList . edgeMap

lookupNode :: NodeId -> Diagram -> Maybe Node
lookupNode n = M.lookup n . nodeMap

lookupEdge :: EdgeId -> Diagram -> Maybe Edge
lookupEdge e = M.lookup e . edgeMap

-- | Boundary nodes in qubit order.
inputs, outputs :: Diagram -> [NodeId]
inputs d = M.elems (M.fromList [(i, n) | (n, Input i) <- nodes d])
outputs d = M.elems (M.fromList [(i, n) | (n, Output i) <- nodes d])
