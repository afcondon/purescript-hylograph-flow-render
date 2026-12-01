-- | The abacus engine (0.8): `DataViz.Layout.Abacus` (hylograph-layout
-- | 0.7.0) as one engine among those the renderer draws, as the Sankey
-- | engine is that library's Sankey layout.
-- |
-- | A node is a grid of **counted units**, each worth `Options.worth` of
-- | what the edges carry (`Options.quantity`), where a Sankey has a bar as
-- | tall as its throughput; an edge is a **wire**, a thin line that says
-- | only that two nodes are joined. What arises in a node (more goes out
-- | than came in) is told from what was carried into it, and a unit
-- | carried in is of the kind of the node it came from. The columns, the
-- | order down a column, the lanes of long wires and the wires that turn
-- | back are the Sankey layout's, as the library has them: a long wire has
-- | a lane in every column it passes, and a wire that closes a cycle runs
-- | back below everything.
-- |
-- | THE ENGINE IS THE TRANSLATION, and three things the library cannot be
-- | asked for:
-- |
-- | - **Every edge placed.** The library draws one wire for each ordered
-- |   pair of nodes joined, however many links join them; the projection
-- |   may have several edges between one pair (an item to each reader).
-- |   Each edge is placed, on the one wire of its pair: so parallel edges
-- |   are one line, drawn once over another, and each keeps its own place
-- |   in the layout (a morph tracks every one). An edge that carries none
-- |   of the quantity is given a millionth of a unit, so that it has a
-- |   wire; its node's count is unchanged by it. An edge from a node to
-- |   itself (the library draws none) loops under its node.
-- | - **Open groups, outlined.** As in the Sankey engine: the library runs
-- |   once to learn where it would put everything, an order is made from
-- |   that (at each level of the grouping, the groups and the loose nodes
-- |   by the mean height of what is in them), it runs again held to that
-- |   order (`nodeSort`, which the library passes to the Sankey layout,
-- |   lanes included), and `Internal.Bands` moves boxes down until every
-- |   outline has its padding and its strip and holds nothing else. The
-- |   wires' ends, their lanes and their channels go with what they meet.
-- | - **A node no edge touches** stands under the picture, one empty unit,
-- |   unless it is in an open group: then in its group's first column.
-- |
-- | Not kept: the nodes of one column start at its left side and are as
-- | broad as their grids, so their middles are not in one line
-- | (`LayersAligned` is not promised); and nothing here is as broad as a
-- | quantity says (no `Widths…` promise). The laws of the units themselves
-- | (how many, which kinds, what arises) are the library's, held by its
-- | own suite (`AbacusSpec`); `unitsOf` gives them, in the layout's
-- | coordinates, for the tree (`Hylograph.Flow.Render.Abacus.Tree`).
module Hylograph.Flow.Render.Abacus
  ( Options
  , defaultOptions
  , Units
  , Laid
  , abacus
  , laidOut
  , worthFor
  , kindOf
  ) where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Foldable (foldl, sum)
import Data.Int (toNumber)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.Number (isFinite)
import Data.Set as Set
import Data.Tuple (Tuple(..))
import DataViz.Layout.Abacus (AbacusConfig, AbacusLayout, AbacusLink, AbacusUnit, AbacusWire, Composition(..), Lanes(..), LaneSlot, UnitMark(..), UnitWorth(..), WireCourse(..), WireSegment(..), computeLayout, defaultAbacusConfig, niceWorthFor, wireSegments)
import DataViz.Layout.Sankey.Lanes (computeLayoutWithLanes, laneOf)
import DataViz.Layout.Sankey.Types (Alignment(..), LinkColorMode(..), defaultSankeyConfig)
import Hylograph.Flow (Edge, ElementKey, GroupId(..), Projection)
import Hylograph.Flow.Render.Engine (Box, Course(..), Direction(..), Engine(..), Layout, Picture, PlacedEdge, PlacedNode, PlacedOutline, Promise(..), openPaths)
import Hylograph.Flow.Render.Internal.Bands (Block(..), arrange)
import Hylograph.Flow.Render.Route (Ink(..), Piece, Point, Route(..))
import Hylograph.Flow.Render.Route as Route
import Hylograph.Flow.Render.Text (estimateWidth)

-- | `worth`: what one unit is worth, in the measure of `quantity`.
-- | `quantity`: what an edge carries (below zero is none). `unitSize`,
-- | `unitGap`, `unitsPerLine`: a unit's side, the gap between two, how many
-- | to a line. `nodeGap`: between two nodes of a column, below a node's
-- | name. `layerGap`: between one column and the next. `labelRoom`: under a
-- | node's units, for its name. `length`: where given, the columns are
-- | spread apart until the picture is as long along the flow as this
-- | (never closer than `layerGap`). `hairline`: a wire's stroke.
type Options wire =
  { worth :: UnitWorth
  , quantity :: Edge wire -> Number
  , unitSize :: Number
  , unitGap :: Number
  , unitsPerLine :: Int
  , nodeGap :: Number
  , layerGap :: Number
  , labelRoom :: Number
  , length :: Maybe Number
  , hairline :: Number
  }

-- | Units 5 square and 1.5 apart, ten to a line; 16 under a node for its
-- | name, 14 more to the next; columns 44 apart.
defaultOptions :: forall wire. UnitWorth -> (Edge wire -> Number) -> Options wire
defaultOptions worth quantity =
  { worth
  , quantity
  , unitSize: 5.0
  , unitGap: 1.5
  , unitsPerLine: 10
  , nodeGap: 14.0
  , layerGap: 44.0
  , labelRoom: 16.0
  , length: Nothing
  , hairline: 1.25
  }

-- | Each node's units, by the node's place in the projection, in the
-- | layout's coordinates; and what a unit is worth. A unit's kind is the
-- | place of the node it was carried from, or of its own node where it
-- | arose there (`kindOf`).
type Units = { byNode :: Map Int (Array (AbacusUnit Int)), worth :: UnitWorth }

-- | A layout and its units.
type Laid wire = { layout :: Layout wire, units :: Units }

-- | The kind of the links into and out of a node: the place of the node
-- | they leave. So a unit carried in is of the node it came from, and a
-- | unit that arises is of its own node.
kindOf :: forall wire. Projection wire -> Edge wire -> Int
kindOf projection edge = fromMaybe 0 (Array.findIndex (\n -> n.key == edge.from) projection.nodes)

-- | The worth at which the busiest node of a projection is no more than
-- | `most` units: 1, 2 or 5 times a power of ten (`niceWorthFor`).
worthFor :: forall wire. Int -> (Edge wire -> Number) -> Projection wire -> UnitWorth
worthFor most quantity projection = niceWorthFor most (linksOf quantity projection 0.0)

-- | The library's links of a projection: one for each edge both of whose
-- | ends are nodes, named by the nodes' places; at least `least`.
linksOf :: forall wire. (Edge wire -> Number) -> Projection wire -> Number -> Array (AbacusLink Int)
linksOf quantity projection least = Array.mapMaybe identity $ projection.edges <#> \edge -> ado
  from <- Map.lookup edge.from (indexOf projection)
  to <- Map.lookup edge.to (indexOf projection)
  in { s: nameOf from, t: nameOf to, v: max least (sound (quantity edge)), kind: from }
  where
  sound q = if isFinite q && q > 0.0 then q else 0.0

indexOf :: forall wire. Projection wire -> Map ElementKey Int
indexOf projection = foldl (\m (Tuple i n) -> if Map.member n.key m then m else Map.insert n.key i m) Map.empty (Array.mapWithIndex Tuple projection.nodes)

nameOf :: Int -> String
nameOf i = "node:" <> show i

-- | The abacus engine: it promises `FlowsForward`, `StaysWithin` and
-- | `LiesFlat` (its wires are lines, and a wire turned back turns round
-- | quarter circles). See the module's header for what it keeps.
abacus :: forall wire. Options wire -> Engine wire
abacus options = Engine
  { name: "abacus"
  , promises: [ FlowsForward, StaysWithin, LiesFlat ]
  , layout: \picture projection -> (laidOut options picture projection).layout
  }

-- | The layout and its units; spread along the flow to `options.length`
-- | where that is given.
laidOut :: forall wire. Options wire -> Picture -> Projection wire -> Laid wire
laidOut options picture projection = case options.length of
  Nothing -> once
  Just length ->
    let
      columns = Array.length (Array.nub (Array.mapMaybe _.layer once.layout.nodes))
      extra = if columns >= 2 then (length - once.layout.width) / toNumber (columns - 1) else 0.0
    in
      if extra > 0.5 then placed (options { layerGap = options.layerGap + extra }) picture projection else once
  where
  once = placed options picture projection

placed :: forall wire. Options wire -> Picture -> Projection wire -> Laid wire
placed options given projection =
  { layout:
      { direction: LeftToRight
      , nodes: Array.sortWith _.index (map (\n -> n { box = shiftBox n.box }) (inChart <> shelved))
      , edges: Array.sortWith _.index (map (\e -> e { route = shiftRoute e.route }) placedEdges)
      , outlines: map (\o -> o { box = shiftBox o.box }) outlines
      , width: rightMost - leftMost + 2.0 * margin
      , height: bottomMost - topMost + 2.0 * margin
      }
  , units:
      { byNode: Map.fromFoldable ((inChart <> shelved) <#> \n -> Tuple n.index (unitsAt n))
      , worth: options.worth
      }
  }
  where
  margin = 2.0

  -- ---- the library's input -------------------------------------------------
  index = indexOf projection
  links = linksOf options.quantity projection (1.0e-6 * worthNumber)
  worthNumber = case options.worth of
    UnitWorth w -> if isFinite w && w > 0.0 then w else 1.0
  mentioned = Set.fromFoldable (links >>= \link -> [ link.s, link.t ])

  -- the first link of each pair of different nodes: the one that asks for
  -- the pair's lanes, as the library has it
  leading = Set.fromFoldable $ map _.place $ Array.nubByEq (\a b -> a.s == b.s && a.t == b.t) $
    Array.filter (\l -> l.s /= l.t) (Array.mapWithIndex (\place link -> { place, s: link.s, t: link.t }) links)

  sankeyConfig = (defaultSankeyConfig 1000.0 1000.0)
    { alignment = Left
    , linkColorMode = StaticColor ""
    , nodePadding = options.nodeGap
    }

  config :: AbacusConfig
  config = (defaultAbacusConfig options.worth)
    { unitsPerLine = options.unitsPerLine
    , unitSize = options.unitSize
    , unitGap = options.unitGap
    , composition = IncomingAndArising
    , lanes = WithLanes { gap: laneGap }
    , nodeGap = options.nodeGap
    , layerGap = options.layerGap
    , labelRoom = { above: 0.0, below: options.labelRoom }
    , nodeMinWidth = \name -> fromMaybe 0.0 (Map.lookup name labelWidths)
    , sankey = sankeyConfig
    }
  laneGap = 6.0

  labelWidths :: Map String Number
  labelWidths = Map.fromFoldable (Array.mapWithIndex (\i n -> Tuple (nameOf i) (labelWidth n.label)) projection.nodes)

  -- ---- open groups -----------------------------------------------------------
  homes = map openPaths given.groups

  numbers :: Map String Int
  numbers = Map.fromFoldable (Array.mapWithIndex (\i _ -> Tuple (nameOf i) i) projection.nodes)

  pathOf :: String -> Array GroupId
  pathOf name = fromMaybe [] do
    home <- homes
    i <- Map.lookup name numbers
    n <- Array.index projection.nodes i
    pure (home.pathOf n.key)

  names = Array.mapWithIndex (\i _ -> nameOf i) projection.nodes
  grouped = Array.any (\name -> not (Array.null (pathOf name))) names

  rows = links <#> \link -> { s: link.s, t: link.t, v: link.v }
  first = computeLayoutWithLanes (\place _ -> Set.member place leading) rows sankeyConfig

  commonPath :: Array GroupId -> Array GroupId -> Array GroupId
  commonPath a b = Array.catMaybes (Array.takeWhile isJust (Array.zipWith (\x y -> if x == y then Just x else Nothing) a b))

  waypointPath :: String -> Array GroupId
  waypointPath name = fromMaybe [] do
    lane <- laneOf name
    row <- Array.index rows lane.link
    pure (commonPath (pathOf row.s) (pathOf row.t))

  strays = Array.filter (\name -> not (Set.member name mentioned) && not (Array.null (pathOf name))) names
  strayNames = Set.fromFoldable strays

  entries :: Array Entry
  entries = Array.mapWithIndex (\place entry -> { name: entry.name, order: place, centre: entry.centre, path: entry.path }) $
    (first.nodes <#> \n -> { name: n.name, centre: Just ((n.y0 + n.y1) / 2.0), path: pathOf n.name })
      <> (first.waypoints <#> \n -> { name: n.name, centre: Just ((n.y0 + n.y1) / 2.0), path: waypointPath n.name })
      <> (strays <#> \name -> { name, centre: Nothing, path: pathOf name })

  order = shapes 0 entries

  position :: Map String Int
  position = Map.fromFoldable (Array.mapWithIndex (\place name -> Tuple name place) (Array.concatMap inOrder order))

  placeOf name = fromMaybe top (Map.lookup name position)

  -- ---- the abacus ---------------------------------------------------------------
  laid :: AbacusLayout Int
  laid = computeLayout links
    if grouped then config { sankey = sankeyConfig { nodeSort = Just (\a b -> compare (placeOf a.name) (placeOf b.name)) } }
    else config

  byName = Map.fromFoldable (laid.nodes <#> \n -> Tuple n.name n)

  -- each lane slot, by its waypoint's name in the first pass
  waypointNames = Map.fromFoldable (first.waypoints # Array.mapMaybe \w -> laneOf w.name <#> \lane -> Tuple (Tuple lane.link lane.layer) w.name)
  laneName :: Int -> Int -> String
  laneName link layer = fromMaybe ("lane " <> show link <> " " <> show layer) (Map.lookup (Tuple link layer) waypointNames)

  slotsOf :: AbacusWire Int -> Array LaneSlot
  slotsOf wire = case wire.course of
    Laned { through } -> through
    _ -> []

  laneBoxes = laid.wires >>= \wire -> case Array.head wire.links of
    Nothing -> []
    Just link -> slotsOf wire <#> \slot -> { name: laneName link slot.layer, layer: slot.layer, top: slot.y - laneGap / 2.0, height: laneGap, left: slot.x0, right: slot.x1 }

  -- ---- room made down the page --------------------------------------------------
  columnOf :: Map Int { left :: Number, right :: Number }
  columnOf = foldl (\m c -> Map.insertWith (\a b -> { left: min a.left b.left, right: max a.right b.right }) c.layer { left: c.left, right: c.right } m) Map.empty
    ((laid.nodes <#> \n -> { layer: n.layer, left: n.x0, right: max n.x1 (n.x0 + fromMaybe 0.0 (Map.lookup n.name labelWidths)) }) <> (laneBoxes <#> \l -> { layer: l.layer, left: l.left, right: l.right }))

  leafOf :: String -> Maybe { layer :: Int, top :: Number, height :: Number }
  leafOf name = case Map.lookup name byName of
    Just n -> Just { layer: n.layer, top: n.y0, height: n.y1 - n.y0 + options.labelRoom }
    Nothing -> Array.find (\l -> l.name == name) laneBoxes <#> \l -> { layer: l.layer, top: l.top, height: l.height }

  strayLayer :: String -> Int
  strayLayer name =
    let
      path = pathOf name
      beside = entries # Array.mapMaybe \entry ->
        if Array.take (Array.length path) entry.path == path then _.layer <$> leafOf entry.name else Nothing
    in
      fromMaybe 0 (Array.head (Array.sort beside))

  blockOf :: Shape -> Block
  blockOf = case _ of
    One name -> case leafOf name of
      Just leaf -> Single { name, layer: leaf.layer, top: Just leaf.top, height: leaf.height }
      Nothing -> Single { name, layer: strayLayer name, top: Nothing, height: options.unitSize + options.labelRoom }
    Many group within -> Cluster group (map blockOf within)

  arranged = arrange { gap: options.nodeGap, padding: given.outline.padding, header: given.outline.header } (if grouped then map blockOf order else [])

  -- how far each box moved down
  lift :: String -> Number
  lift name = case Map.lookup name arranged.tops, leafOf name of
    Just now, Just leaf -> now - leaf.top
    _, _ -> 0.0

  chartBottom = foldl (\most n -> max most (n.y1 + options.labelRoom)) 0.0 laid.nodes
  sink = max 0.0 (arranged.bottom - chartBottom)

  -- ---- nodes (before the last shift) ----------------------------------------------------
  inChart :: Array PlacedNode
  inChart = Array.catMaybes $ Array.mapWithIndex
    ( \i node ->
        let
          name = nameOf i
        in
          case Map.lookup name byName of
            Just n -> Just { index: i, node, box: { x: n.x0, y: n.y0 + lift name, width: n.x1 - n.x0, height: n.y1 - n.y0 }, layer: Just n.layer, words: Nothing, ports: [] }
            Nothing | Set.member name strayNames -> Map.lookup name arranged.tops <#> \y ->
              { index: i, node, box: { x: maybe 0.0 _.left (Map.lookup (strayLayer name) columnOf), y, width: options.unitSize, height: options.unitSize }, layer: Just (strayLayer name), words: Nothing, ports: [] }
            Nothing -> Nothing
    )
    projection.nodes

  -- the units of a node as placed: the library's, gone with its box; one
  -- empty unit for a node the library did not place
  unitsAt :: PlacedNode -> Array (AbacusUnit Int)
  unitsAt n = case Map.lookup (nameOf n.index) byName of
    Just found -> found.units <#> \u -> u { x = u.x + (n.box.x + dx - found.x0), y = u.y + (n.box.y + dy - found.y0) }
    Nothing -> [ { x: n.box.x + dx, y: n.box.y + dy, size: options.unitSize, mark: Empty } ]

  -- ---- wires -------------------------------------------------------------------------
  wireOf :: Map (Tuple String String) (AbacusWire Int)
  wireOf = Map.fromFoldable (laid.wires <#> \w -> Tuple (Tuple w.source w.target) w)

  moved :: AbacusWire Int -> AbacusWire Int
  moved wire = wire
    { from = wire.from { y = wire.from.y + lift wire.source }
    , to = wire.to { y = wire.to.y + lift wire.target }
    , course = case wire.course of
        Onward o -> Onward o
        Laned l -> Laned l { through = l.through <#> \slot -> slot { y = slot.y + fromMaybe 0.0 (Array.head wire.links <#> \link -> lift (laneName link slot.layer)) } }
        TurningBack t -> TurningBack t { under = t.under + sink }
    }

  placedEdges :: Array (PlacedEdge wire)
  placedEdges = Array.catMaybes $ Array.mapWithIndex
    ( \i edge -> do
        from <- Map.lookup edge.from index
        to <- Map.lookup edge.to index
        if from == to then do
          n <- Array.find (\p -> p.index == from) inChart
          pure { index: i, edge, route: selfLoop n.box, course: Backward }
        else do
          wire <- Map.lookup (Tuple (nameOf from) (nameOf to)) wireOf
          let w = moved wire
          pieces <- NonEmptyArray.fromArray (wireSegments w <#> pieceOf)
          pure
            { index: i
            , edge
            , route: Ribbon { from: w.from, pieces, breadth: options.hairline, ink: Hairline options.hairline }
            , course: case w.course of
                TurningBack _ -> Backward
                _ -> Forward
            }
    )
    projection.edges

  pieceOf :: WireSegment -> Piece
  pieceOf = case _ of
    Straight _ to -> Route.Straight to
    Curved _ leaving arriving to -> Route.Curved { leaving, arriving, to }

  -- a loop from a node's right side, under it and its name, into its left
  selfLoop :: Box -> Route
  selfLoop box =
    let
      line = Route.turnedBack { from: { x: box.x + box.width, y: box.y + box.height / 2.0 }, to: { x: box.x, y: box.y + box.height / 2.0 }, under: box.y + box.height + options.labelRoom - 2.0, radius: 3.0 }
    in
      Ribbon { from: line.from, pieces: line.pieces, breadth: options.hairline, ink: Hairline options.hairline }

  -- ---- outlines ----------------------------------------------------------------------
  deepest = foldl (\most frame -> max most (frame.levels + 1)) 1 arranged.frames
  across = max 0.0 (min given.outline.padding ((options.layerGap / 2.0 - 2.0) / toNumber deepest))

  outlines :: Array PlacedOutline
  outlines = arranged.frames <#> \frame ->
    let
      within = toNumber (frame.levels + 1) * across
      leftEdge = maybe 0.0 _.left (Map.lookup frame.firstLayer columnOf)
      rightEdge = maybe leftEdge _.right (Map.lookup frame.lastLayer columnOf)
    in
      { group: frame.group
      , name: case homes of
          Just home -> home.nameOf frame.group
          Nothing -> case frame.group of
            GroupId g -> g
      , box: { x: leftEdge - within, y: frame.top, width: rightEdge - leftEdge + 2.0 * within, height: frame.bottom - frame.top }
      , header: given.outline.header
      , depth: frame.depth
      , parent: frame.parent
      , members: Array.sort (Array.mapMaybe (\name -> Map.lookup name numbers) frame.leaves)
      }

  -- ---- nodes no edge touches and no open group holds: a row under everything ---------
  aboveShelf = foldl max (chartBottom + sink) ((outlines <#> \o -> o.box.y + o.box.height) <> (placedEdges <#> \e -> inkBottom e.route))
  inkBottom route = foldl (\most p -> max most p.y) 0.0 (Route.flatten route) + options.hairline
  shelved :: Array PlacedNode
  shelved = Array.mapWithIndex (\place n -> n { box = n.box { x = toNumber place * (options.unitSize + options.layerGap) } }) $ Array.catMaybes $ Array.mapWithIndex
    ( \i node ->
        let
          name = nameOf i
        in
          if Map.member name byName || Set.member name strayNames then Nothing
          else Just { index: i, node, box: { x: 0.0, y: aboveShelf + options.nodeGap, width: options.unitSize, height: options.unitSize }, layer: Nothing, words: Nothing, ports: [] }
    )
    projection.nodes

  -- ---- the picture's extent, and the shift that puts it at the margin -------------------
  everything :: Array Box
  everything =
    ((inChart <> shelved) <#> \n -> n.box { width = max n.box.width (fromMaybe 0.0 (Map.lookup (nameOf n.index) labelWidths)), height = n.box.height + options.labelRoom })
      <> (outlines <#> _.box)
      <> (placedEdges <#> \e -> reachOf e.route)

  reachOf :: Route -> Box
  reachOf route =
    let
      points = Route.flatten route
      h = options.hairline
      x0 = foldl (\least p -> min least p.x) infinity points
      x1 = foldl (\most p -> max most p.x) (-infinity) points
      y0 = foldl (\least p -> min least p.y) infinity points
      y1 = foldl (\most p -> max most p.y) (-infinity) points
    in
      { x: x0 - h, y: y0 - h, width: x1 - x0 + 2.0 * h, height: y1 - y0 + 2.0 * h }
  infinity = 1.0 / 0.0

  leftMost = foldl (\least b -> min least b.x) 0.0 everything
  topMost = foldl (\least b -> min least b.y) 0.0 everything
  rightMost = foldl (\most b -> max most (b.x + b.width)) 0.0 everything
  bottomMost = foldl (\most b -> max most (b.y + b.height)) 0.0 everything
  dx = margin - leftMost
  dy = margin - topMost

  shiftPoint :: Point -> Point
  shiftPoint p = { x: p.x + dx, y: p.y + dy }

  shiftBox :: Box -> Box
  shiftBox b = b { x = b.x + dx, y = b.y + dy }

  shiftRoute :: Route -> Route
  shiftRoute = case _ of
    Ribbon ribbon -> Ribbon ribbon { from = shiftPoint ribbon.from, pieces = ribbon.pieces <#> case _ of
      Route.Straight to -> Route.Straight (shiftPoint to)
      Route.Curved c -> Route.Curved { leaving: shiftPoint c.leaving, arriving: shiftPoint c.arriving, to: shiftPoint c.to } }
    other -> other

-- | How broad a node's name is under it, at 11 pixels, at most 160.
labelWidth :: String -> Number
labelWidth words = min 160.0 (estimateWidth 11.0 words * 1.06 + 4.0)

-- | A box to be ordered: a node or a lane. `centre`: where the first pass
-- | put its middle; `Nothing` for a node it did not place. `path`: the open
-- | groups it is in.
type Entry = { name :: String, order :: Int, centre :: Maybe Number, path :: Array GroupId }

-- | The order things are to stand in, top to bottom.
data Shape
  = One String
  | Many GroupId (Array Shape)

-- | At each level: the loose boxes and the groups, by the mean height of
-- | what the first pass placed in each; what it placed nothing of, last.
shapes :: Int -> Array Entry -> Array Shape
shapes depth within = map _.shape (Array.sortWith _.key (loose <> clusters))
  where
  loose = Array.filter (\entry -> Array.length entry.path == depth) within <#> \entry ->
    { key: Tuple (isNothing entry.centre) (Tuple (fromMaybe 0.0 entry.centre) entry.order), shape: One entry.name }
  deeper = Array.filter (\entry -> Array.length entry.path > depth) within
  clusters = Array.nub (Array.mapMaybe (\entry -> Array.index entry.path depth) deeper) <#> \group ->
    let
      inside = Array.filter (\entry -> Array.index entry.path depth == Just group) deeper
      centres = Array.mapMaybe _.centre inside
      mean = if Array.null centres then 0.0 else sum centres / toNumber (Array.length centres)
    in
      { key: Tuple (Array.null centres) (Tuple mean (foldl (\least entry -> min least entry.order) top inside)), shape: Many group (shapes (depth + 1) inside) }

inOrder :: Shape -> Array String
inOrder = case _ of
  One name -> [ name ]
  Many _ within -> Array.concatMap inOrder within
