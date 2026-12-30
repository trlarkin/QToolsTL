-- | The representation of diagrams, and unchecked edits. Not exposed by the
-- package, so code outside it can change a diagram only with "ZX.Rewrite".
module ZX.Diagram.Internal where

import qualified Data.Map.Strict as M
import ZX.Phase
import ZX.Scalar

newtype NodeId = NodeId Int deriving (Eq, Ord)
newtype EdgeId = EdgeId Int deriving (Eq, Ord)

instance Show NodeId where show (NodeId n) = "n" ++ show n
instance Show EdgeId where show (EdgeId n) = "e" ++ show n

data Colour = Z | X deriving (Eq, Ord, Show, Enum, Bounded)

-- | Boundary nodes carry their qubit position, from 0.
data Node = Input Int | Output Int | Spider Colour Phase
  deriving (Eq, Ord, Show)

data EdgeKind = Plain | Hadamard deriving (Eq, Ord, Show, Enum, Bounded)

data Edge = Edge { edgeFrom :: NodeId, edgeTo :: NodeId, edgeKind :: EdgeKind }
  deriving (Eq, Show)

-- | An open multigraph. Parallel edges and self-loops are allowed; every
-- input and output has exactly one edge.
data Diagram = Diagram
  { nodeMap  :: M.Map NodeId Node
  , edgeMap  :: M.Map EdgeId Edge
  , scalar   :: Scalar
  , nextNode :: Int   -- ids are never reused, so a stale id is an error
  , nextEdge :: Int
  } deriving (Eq, Show)

emptyDiagram :: Diagram
emptyDiagram = Diagram M.empty M.empty mempty 0 0

opposite :: Colour -> Colour
opposite Z = X
opposite X = Z

-- | Compose two edges end to end: two Hadamards cancel.
joinKinds :: EdgeKind -> EdgeKind -> EdgeKind
joinKinds a b = if a == b then Plain else Hadamard

isLoop :: Edge -> Bool
isLoop (Edge a b _) = a == b

-- | The end of the edge that is not the given node.
otherEnd :: NodeId -> Edge -> NodeId
otherEnd n (Edge a b _) = if a == n then b else a

incident :: NodeId -> Diagram -> [(EdgeId, Edge)]
incident n d = [p | p@(_, Edge a b _) <- M.toList (edgeMap d), a == n || b == n]

-- | A self-loop uses two legs.
degree :: NodeId -> Diagram -> Int
degree n d = sum [if isLoop e then 2 else 1 | (_, e) <- incident n d]

addNode :: Node -> Diagram -> (NodeId, Diagram)
addNode x d = (n, d { nodeMap = M.insert n x (nodeMap d), nextNode = nextNode d + 1 })
  where n = NodeId (nextNode d)

addEdge :: NodeId -> NodeId -> EdgeKind -> Diagram -> Diagram
addEdge a b k d = d { edgeMap = M.insert (EdgeId (nextEdge d)) (Edge a b k) (edgeMap d)
                    , nextEdge = nextEdge d + 1 }

setNode :: NodeId -> Node -> Diagram -> Diagram
setNode n x d = d { nodeMap = M.insert n x (nodeMap d) }

deleteNode :: NodeId -> Diagram -> Diagram
deleteNode n d = d { nodeMap = M.delete n (nodeMap d) }

deleteEdge :: EdgeId -> Diagram -> Diagram
deleteEdge e d = d { edgeMap = M.delete e (edgeMap d) }

adjustEdge :: (Edge -> Edge) -> EdgeId -> Diagram -> Diagram
adjustEdge f e d = d { edgeMap = M.adjust f e (edgeMap d) }

-- | Move every end of the edge that is at the first node to the second.
moveEnd :: NodeId -> NodeId -> Edge -> Edge
moveEnd old new (Edge a b k) = Edge (go a) (go b) k
  where go n = if n == old then new else n

multiply :: Scalar -> Diagram -> Diagram
multiply s d = d { scalar = scalar d <> s }
