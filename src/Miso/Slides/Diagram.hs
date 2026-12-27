{-# LANGUAGE OverloadedStrings #-}
-- | Simple diagrams for slides: flow charts, rows of fields (e.g., the
-- bits of a machine word), and application graphs drawn as SVG.
--
-- All sizes are in @em@, so diagrams scale with the slide.
module Miso.Slides.Diagram
  ( -- * Layout
    row
  , small
    -- * Flow charts
  , flow
    -- * Fields
  , fields
    -- * Application graphs
  , Graph (..)
  , graph
  , graphWithStack
  ) where

import           Data.Maybe         (fromMaybe)
import           Miso               (MisoString, fromMisoString, ms, text)
import           Miso.CSS           (styleInline_)
import qualified Miso.Html          as H
import qualified Miso.Html.Property as P
import qualified Miso.Svg           as S
import qualified Miso.Svg.Property  as SP

import           Miso.Slides        (Html)

-----------------------------------------------------------------------------
-- Layout

-- | Arrange items side by side, horizontally and vertically centered.
-- Useful for before/after comparisons:
--
-- @
-- 'row' ['graph' before, "⇒", 'graph' after]
-- @
row :: [Html] -> Html
row = H.div_ [P.class_ "row"]

-- | Render small text (@\<small\>@), e.g., a secondary caption inside a 'flow'
-- box.
small :: MisoString -> Html
small s = H.small_ [] [text s]

-----------------------------------------------------------------------------
-- Flow charts

-- | Draw boxes connected by right-pointing arrows (@→@), left to right.
-- Each inner list supplies the items stacked vertically inside one box.
--
-- @
-- 'flow'
--   [ ["Parse", 'small' "with layout"]
--   , ["Type check"]
--   , ["Compile", 'small' "to combinators"]
--   ]
-- @
flow :: [[Html]] -> Html
flow = H.div_ [P.class_ "flow"] . arrows . map (H.div_ [P.class_ "box"])
  where
    arrows (a : b : xs) = a : H.div_ [P.class_ "arrow"] ["→"] : arrows (b : xs)
    arrows xs           = xs

-----------------------------------------------------------------------------
-- Fields

-- | Draw a row of adjacent rectangular cells, given @(width, content)@ pairs.
-- Each width unit is @0.5em@ of the cell text, making this handy for bit
-- layouts of machine words or headers:
--
-- @
-- 'fields' [(29, "address"), (3, "00")]
-- @
fields :: [(Int, Html)] -> Html
fields = H.div_ [P.class_ "fields"] . map field
  where
    field (w, x) =
      H.div_ [P.class_ "field", styleInline_ ("width: calc(" <> ms w <> " * 0.5em)")] [x]

-----------------------------------------------------------------------------
-- Application graphs

-- | An application graph, as a graph-reduction runtime sees it.
--
-- ':@' is left-associative (@infixl 9@), matching normal function application.
-- Use 'Share' and 'Ref' to draw shared subgraphs or cycles (every 'Ref' name
-- must have a matching 'Share' in the same graph).
--
-- @
-- -- S f g x ⇒ f x (g x), with x shared and the root updated in place
-- sAfter :: 'Graph'
-- sAfter = 'Mark' ('Alloc' ('Leaf' "f" ':@' 'Ref' "x") ':@' 'Alloc' ('Leaf' "g" ':@' 'Share' "x" ('Leaf' "x")))
-- @
data Graph
  = Graph :@ Graph          -- ^ binary application node (@\@@): function on the left, argument on the right
  | Ind Graph               -- ^ indirection node (a dot) pointing to a single target
  | Leaf MisoString         -- ^ leaf label: a combinator, constant, or variable
  | Mark Graph              -- ^ highlight the top node in red (e.g., updated in place)
  | Alloc Graph             -- ^ highlight the top node in blue (e.g., newly allocated)
  | Label MisoString Graph  -- ^ attach a small annotation label beside the top node
  | Share MisoString Graph  -- ^ bind a name to the top node so 'Ref' or 'graphWithStack' can point to it
  | Ref MisoString          -- ^ draw an edge to the node named by 'Share'
infixl 9 :@

data Highlight = Plain | Red | Blue
  deriving (Eq)

data NodeKind = AppNode | IndNode | LeafNode MisoString

data Node = Node
  { nodeX    :: Double
  , nodeY    :: Double
  , nodeKind :: NodeKind
  , nodeMark :: Highlight
  , nodeNote :: Maybe MisoString   -- Optional small annotation beside the node
  }

type Point = (Double, Double)

data Edge = Edge
  { edgeFrom     :: Point
  , edgeTo       :: Point
  , edgeCorridor :: Maybe Double  -- ^ empty x-corridor beside the left subtree, for routed Ref edges
  , edgeIsRef    :: Bool
  }

-- Layout, in em.  Leaves get consecutive horizontal slots (wide enough for
-- their labels); an application is centered above its two children.
leafWidth :: MisoString -> Double
leafWidth l = max 1.8 (0.54 * fromIntegral (length (fromMisoString l :: String)) + 0.9)

levelHeight :: Double
levelHeight = 1.45

isRef :: Graph -> Bool
isRef (Ref _)     = True
isRef (Mark g)    = isRef g
isRef (Alloc g)   = isRef g
isRef (Label _ g) = isRef g
isRef _           = False

distPtSeg :: Point -> Point -> Point -> Double
distPtSeg (px, py) (ax, ay) (bx, by) =
  let dx = bx - ax
      dy = by - ay
      t  = max 0 (min 1 (((px - ax) * dx + (py - ay) * dy) / (dx * dx + dy * dy)))
      cx = ax + t * dx
      cy = ay + t * dy
  in  sqrt ((px - cx) * (px - cx) + (py - cy) * (py - cy))

layout :: Graph -> ([Node], [Edge], Double, [(MisoString, Point)])
layout g = (nodes, edges, width, names)
  where
    (_, width, nodes, edges, names) = go 0 Plain Nothing 0 g
    find n = fromMaybe (error ("Miso.Slides.Diagram: no node " ++ show n)) (lookup n names)
    go :: Int -> Highlight -> Maybe MisoString -> Double -> Graph
       -> (Point, Double, [Node], [Edge], [(MisoString, Point)])
    go d m note s gr = case gr of
      Leaf l ->
        let w = leafWidth l
            p = (s + w / 2, y d)
        in  (p, s + w, [uncurry Node p (LeafNode l) m note], [], [])
      Ind h ->
        let (ph, s1, n1, e1, v1) = go (d + 1) Plain Nothing s h
            p = (fst ph, y d)
            e = Edge p ph Nothing (isRef h)
        in  (p, s1, uncurry Node p IndNode m note : n1, e : e1, v1)
      Mark h -> go d Red note s h
      Alloc h -> go d Blue note s h
      Label t h -> go d m (Just t) s h
      Share n h ->
        let (p, s', ns, es, env) = go d m note s h
        in  (p, s', ns, es, (n, p) : env)
      Ref n -> (find n, s, [], [], [])
      f :@ a ->
        let (pf, s1, n1, e1, v1) = go (d + 1) Plain Nothing s f
            (pa, s2', n2, e2, v2) = go (d + 1) Plain Nothing s1 a
            backA = isRef a && snd pa <= y d
            backF = isRef f && snd pf <= y d
            corrA = s1 + 0.4
            s2 = if backA then s2' + 0.8 else s2'
            mid = (fst pf + fst pa) / 2
            x | backA                      = (fst pf + corrA) / 2
              | backF                      = fst pa - 0.6
              | isRef a && fst pf < fst pa = min mid (fst pf + 0.9)
              | isRef f && fst pf > fst pa = max mid (fst pa - 0.9)
              | otherwise                  = mid
            p = (x, y d)
            ef = Edge p pf Nothing (isRef f)
            ea = Edge p pa (if isRef a then Just corrA else Nothing) (isRef a)
        in  (p, s2, uncurry Node p AppNode m note : n1 ++ n2, ef : ea : e1 ++ e2, v1 ++ v2)
    y d = (fromIntegral d + 0.5) * levelHeight

-- | Render an application 'Graph' as an inline SVG.
--
-- Applications are drawn as @\@@ circles with arrows to the function (left)
-- and argument (right).  Back-edges (cycles) and obstructed 'Ref' edges are
-- routed smoothly around the outside of the graph.
graph :: Graph -> Html
graph = graphWithStack []

-- | Render an application 'Graph' with a pointer stack column drawn to its
-- left.
--
-- Each name in the list must match a 'Share' node in the graph, ordered from
-- bottom to top of the stack.  Each entry is drawn as a stack cell with a
-- pointer arrow to its target node, and an @sp@ arrow points at the top
-- (last) entry.  Passing @[]@ is equivalent to 'graph'.
graphWithStack :: [MisoString]  -- ^ 'Share' node names on the stack, bottom to top
               -> Graph         -- ^ application graph to draw
               -> Html
graphWithStack stk g =
  H.div_ [P.class_ "graph"]
    [ S.svg_ [ SP.viewBox_ ("0 0 " <> u fullW <> " " <> u fullH)
             , styleInline_ ("width: calc(" <> ms (round (fullW * 10) :: Int) <> " * 0.1em)")
             ]
        (map edge edges ++ map node nodes ++ stackElems)
    ]
  where
    (rawNodes, rawEdges, width, names) = layout g
    hasStack = not (null stk)
    xOff   = if hasStack then 4.6 else 0
    topPad = if hasStack then 0.9 else 0
    shiftPt (px, py) = (px + xOff, py + topPad)
    nodes = [ n { nodeX = nodeX n + xOff, nodeY = nodeY n + topPad } | n <- rawNodes ]
    edges = [ e { edgeFrom     = shiftPt (edgeFrom e)
                , edgeTo       = shiftPt (edgeTo e)
                , edgeCorridor = (+ xOff) <$> edgeCorridor e
                }
            | e <- rawEdges
            ]
    findName nm = shiftPt $ fromMaybe (error ("Miso.Slides.Diagram: no node " ++ show nm)) (lookup nm names)
    baseH = maximum (0 : map nodeY nodes) + levelHeight / 2
    stackH = if hasStack then topPad + (fromIntegral (length stk) + 0.9) * levelHeight else 0
    hitsNode p1 p2 =
      any (\n -> let p = (nodeX n, nodeY n) in p /= p1 && p /= p2 && distPtSeg p p1 p2 < 0.58) nodes
    isLooped e = snd (edgeTo e) <= snd (edgeFrom e) || (edgeIsRef e && hitsNode (edgeFrom e) (edgeTo e))
    loopBotY e =
      let cx = fromMaybe (fst (edgeFrom e) + 0.75) (edgeCorridor e)
          maxY = maximum (snd (edgeFrom e) : snd (edgeTo e)
                          : [ nodeY n | n <- nodes, nodeX n >= cx - 0.8 && nodeX n <= xOff + width ])
      in  maxY + levelHeight / 2 + 0.45
    loopedEdges = filter isLooped edges
    fullW = xOff + (if null loopedEdges then width else width + 1.2)
    fullH = maximum (baseH : stackH : map ((+ 0.4) . loopBotY) loopedEdges)
    -- SVG user units: 100 per em.
    u :: Double -> MisoString
    u x = ms (round (x * 100) :: Int)
    arrowHead col tx ty ux uy =
      let px = -uy
          py = ux
          alen = 0.22
          awid = 0.11
          bx = tx - alen * ux
          by = ty - alen * uy
          pts = u tx <> "," <> u ty <> " "
             <> u (bx + awid * px) <> "," <> u (by + awid * py) <> " "
             <> u (bx - awid * px) <> "," <> u (by - awid * py)
      in  S.polygon_ [ SP.points_ pts, SP.fill_ col ]
    -- Pointer stack column drawn to the left of the graph.
    stackElems
      | not hasStack = []
      | otherwise =
          let cellW = 1.2
              cellX = 2.55
              leftX = cellX - cellW / 2
              rightX' = cellX + cellW / 2
              nCells = length stk
              cellTop i = topPad + fromIntegral i * levelHeight
              cellMid i = cellTop i + levelHeight / 2
              hdr = S.text_ [ SP.x_ (u cellX), SP.y_ (u (topPad - 0.42))
                            , SP.textAnchor_ "middle", SP.dominantBaseline_ "central"
                            , SP.fill_ "#666", SP.fontSize_ "68"
                            , SP.fontFamily_ "ui-monospace, Menlo, Consolas, monospace"
                            ]
                      ["stack"]
              mkCell i nm =
                let cy = cellMid i
                    (tx0, ty0) = findName nm
                    dx = tx0 - cellX
                    dy = ty0 - cy
                    len = sqrt (dx * dx + dy * dy)
                    ux = dx / len
                    uy = dy / len
                    tx = tx0 - 0.47 * ux
                    ty = ty0 - 0.47 * uy
                    ex = tx - 0.165 * ux
                    ey = ty - 0.165 * uy
                in  S.g_ []
                      [ S.rect_ [ SP.x_ (u leftX), SP.y_ (u (cellTop i))
                                , P.width_ (u cellW), P.height_ (u levelHeight)
                                , SP.fill_ "#fbeeec", SP.stroke_ "#b33", SP.strokeWidth_ "7"
                                ]
                      , S.circle_ [ SP.cx_ (u cellX), SP.cy_ (u cy), SP.r_ "11", SP.fill_ "#b33" ]
                      , S.line_ [ SP.x1_ (u cellX), SP.y1_ (u cy)
                                , SP.x2_ (u ex), SP.y2_ (u ey)
                                , SP.stroke_ "#b33", SP.strokeWidth_ "7"
                                ]
                      , arrowHead "#b33" tx ty ux uy
                      ]
              -- Open-bottom continuation below the top-of-stack cell.
              botY0 = cellTop nCells
              botY1 = botY0 + 0.75 * levelHeight
              openBot = S.g_ []
                [ S.line_ [ SP.x1_ (u leftX), SP.y1_ (u botY0), SP.x2_ (u leftX), SP.y2_ (u botY1)
                          , SP.stroke_ "#ccc", SP.strokeWidth_ "7", SP.strokeDasharray_ "18 14" ]
                , S.line_ [ SP.x1_ (u rightX'), SP.y1_ (u botY0), SP.x2_ (u rightX'), SP.y2_ (u botY1)
                          , SP.stroke_ "#ccc", SP.strokeWidth_ "7", SP.strokeDasharray_ "18 14" ]
                ]
              -- `sp` pointer arrow into the top-of-stack cell.
              spY = cellMid (nCells - 1)
              spTip = leftX - 0.08
              spPtr = S.g_ []
                [ S.text_ [ SP.x_ (u (leftX - 0.85)), SP.y_ (u spY)
                          , SP.textAnchor_ "end", SP.dominantBaseline_ "central"
                          , SP.fill_ "#b33", SP.fontSize_ "75", SP.fontWeight_ "bold"
                          , SP.fontFamily_ "ui-monospace, Menlo, Consolas, monospace"
                          ]
                    ["sp"]
                , S.line_ [ SP.x1_ (u (leftX - 0.75)), SP.y1_ (u spY)
                          , SP.x2_ (u (spTip - 0.165)), SP.y2_ (u spY)
                          , SP.stroke_ "#b33", SP.strokeWidth_ "7" ]
                , arrowHead "#b33" spTip spY 1 0
                ]
          in  hdr : openBot : zipWith mkCell [0 :: Int ..] stk ++ [spPtr]
    -- An edge stops short of the nodes at its ends, with an arrowhead at
    -- the target end.  Back-edges (cycles) and obstructed Ref edges loop
    -- cleanly around the outside.
    edge e
      | isLooped e =
        let (x1, y1) = edgeFrom e
            (x2, y2) = edgeTo e
            cx = fromMaybe (x1 + 0.75) (edgeCorridor e)
            botY = loopBotY e
            dx0 = cx - x1
            dy0 = max 0.9 (botY - y1)
            l0 = sqrt (dx0 * dx0 + dy0 * dy0)
            ux0 = dx0 / l0
            uy0 = dy0 / l0
            sx = x1 + 0.45 * ux0
            sy = y1 + 0.45 * uy0
            rightX = xOff + width + 0.65
            tx = x2 + 0.47
            ty = y2
            ex = tx + 0.165
            ey = ty
            halfW = (rightX - cx) / 2
            rDrop = min 0.6 ((botY - sy) / 2)
            rBot  = min 1.0 halfW
            rSide = min 1.2 (min ((botY - ty) / 2) halfW)
            rTop  = min 1.2 ((rightX - ex) / 2)
            ctrlY = min (botY - rDrop) (sy + (cx - sx) * (uy0 / max 0.3 ux0))
            dPath = mconcat
              [ "M ", u sx, " ", u sy
              , " Q ", u cx, " ", u ctrlY, " ", u cx, " ", u (botY - rDrop)
              , " Q ", u cx, " ", u botY, " ", u (cx + rBot), " ", u botY
              , " L ", u (rightX - rSide), " ", u botY
              , " Q ", u rightX, " ", u botY, " ", u rightX, " ", u (botY - rSide)
              , " L ", u rightX, " ", u (ty + rSide)
              , " Q ", u rightX, " ", u ty, " ", u (rightX - rTop), " ", u ty
              , " L ", u ex, " ", u ey
              ]
        in  S.g_ []
              [ S.path_ [ SP.d_ dPath, SP.fill_ "none"
                        , SP.stroke_ "#999", SP.strokeWidth_ "7" ]
              , arrowHead "#999" tx ty (-1) 0
              ]
      | otherwise =
        let (x1, y1) = edgeFrom e
            (x2, y2) = edgeTo e
            dx = x2 - x1
            dy = y2 - y1
            len = sqrt (dx * dx + dy * dy)
            ux = dx / len
            uy = dy / len
            sx = x1 + 0.45 * ux
            sy = y1 + 0.45 * uy
            tx = x2 - 0.47 * ux
            ty = y2 - 0.47 * uy
            ex = tx - 0.165 * ux
            ey = ty - 0.165 * uy
        in  S.g_ []
              [ S.line_ [ SP.x1_ (u sx), SP.y1_ (u sy)
                        , SP.x2_ (u ex), SP.y2_ (u ey)
                        , SP.stroke_ "#999", SP.strokeWidth_ "7" ]
              , arrowHead "#999" tx ty ux uy
              ]
    node n =
      let fillCol = case nodeMark n of
            Red   -> "#f3d3cf"
            Blue  -> "#d6e6f5"
            Plain -> "#fdfdfb"
          strokeCol = case nodeMark n of
            Red   -> "#b33"
            Blue  -> "#26b"
            Plain -> "#999"
          leafCol = case nodeMark n of
            Red   -> "#b33"
            Blue  -> "#26b"
            Plain -> "#222"
          base = case nodeKind n of
            AppNode ->
              [ S.circle_ [ SP.cx_ (u (nodeX n)), SP.cy_ (u (nodeY n)), SP.r_ "42"
                          , SP.fill_ fillCol
                          , SP.stroke_ strokeCol
                          , SP.strokeWidth_ "7" ]
              , label "#666" "60" "@"
              ]
            IndNode ->
              [ S.circle_ [ SP.cx_ (u (nodeX n)), SP.cy_ (u (nodeY n)), SP.r_ "42"
                          , SP.fill_ fillCol
                          , SP.stroke_ strokeCol
                          , SP.strokeWidth_ "7" ]
              , S.circle_ [ SP.cx_ (u (nodeX n)), SP.cy_ (u (nodeY n)), SP.r_ "10"
                          , SP.fill_ "#666" ]
              ]
            LeafNode l -> [label leafCol "90" l]
          note = case nodeNote n of
            Nothing -> []
            Just t  ->
              [ S.text_ [ SP.x_ (u (nodeX n - 0.55)), SP.y_ (u (nodeY n - 0.30))
                        , SP.textAnchor_ "end", SP.dominantBaseline_ "central"
                        , SP.fill_ "#b33", SP.fontSize_ "80"
                        , SP.fontWeight_ "bold"
                        , SP.fontFamily_ "ui-monospace, Menlo, Consolas, monospace"
                        , styleInline_ "paint-order: stroke; stroke: #fdfdfb; stroke-width: 24px"
                        ]
                  [text t]
              ]
      in  S.g_ [] (base ++ note)
      where
        label colour size s =
          S.text_ [ SP.x_ (u (nodeX n)), SP.y_ (u (nodeY n))
                  , SP.textAnchor_ "middle", SP.dominantBaseline_ "central"
                  , SP.fill_ colour, SP.fontSize_ size
                  , SP.fontWeight_ (if nodeMark n == Plain then "normal" else "bold")
                  , SP.fontFamily_ "ui-monospace, Menlo, Consolas, monospace"
                    -- a halo in the background colour hides the edges below
                  , styleInline_ "paint-order: stroke; stroke: #fdfdfb; stroke-width: 24px"
                  ]
            [text s]
