module Language.FUnCAL.DotSyntax where

data Graph = Graph Bool GraphType (Maybe ID) [Statement]

data GraphType = Directed | UnDirected

data ID        = IDString String
               | IDInt    Integer
               | IDFloat  Double
               | IDHTML   String
               deriving (Eq, Ord)

data Statement
  = NodeStatement NodeID  [Attribute]
  | EdgeStatement NodeSub [Destination] [Attribute]
  | AttrStatement ASType  [Attribute]
  | AssignmentStatement ID ID
  | SubgraphStatement   Subgraph 

data ASType = ASGraph | ASEdge | ASNode    

data Destination = DirectedEdge   NodeSub
                 | UnDirectedEdge NodeSub

data NodeSub = OfNode     NodeID
             | OfSubgraph Subgraph     

data Subgraph = Subgraph (Maybe ID) [Statement]

data Attribute = Attr ID ID

data NodeID = NodeID ID (Maybe Port) 
data Port = PortI ID (Maybe Compass)
          | PortC Compass

data Compass = N | NE | E | SE | S | SW | W | NW | C | O             

                 
               
