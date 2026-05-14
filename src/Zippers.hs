
module Zippers where

-- a tree of strings and variable number of children
data Tree 
  = Item String
  | Section [Tree]
  deriving Show

-- an example parse tree for a*b+c*d
example1 :: Tree 
example1 = Section [ Section [Item "a", Item "*", Item "b"],
                     Section [Item "+"],
                     Section [Item "c", Item "*", Item "d"]
                   ]


-- Huet's zipper
data Path 
  = Top
  | Node [Tree] Path [Tree]
  deriving Show

type Location 
  = (Tree, Path)


-- make a location from a tree, focusing at the top
fromTree :: Tree -> Location 
fromTree t = (t, Top)

-- get the top-level a tree from a location
toTree :: Location -> Tree
toTree (t, Top) = t
toTree loc      = toTree (go_up loc)


-- navigation 
go_left :: Location -> Location 
go_left (t,p)
  = case p of
      Top ->
        error "left of top"
      Node [] up right ->
        error "left of first"
      Node (l:left) up right ->
        (l, Node left up (t:right))

go_right :: Location -> Location 
go_right (t,p)
  = case p of
      Top ->
        error "right of top"
      Node left up [] ->
        error "right of last"
      Node left up (r:right) ->
        (r, Node (t:left) up right)

go_down :: Location -> Location 
go_down (t,p)
  = case t of
      Item _ ->
        error "down of item"
      Section [] ->
        error "down of empty"
      Section (t1:ts) ->
        (t1, Node [] p ts)

go_up :: Location  -> Location 
go_up (t,p)
  = case p of
      Top ->
        error "up of top"
      Node left up right ->
        (Section (reverse left ++ t:right), up)


-- editing
replace :: Location -> Tree  -> Location 
replace (_, p) t = (t,p)
