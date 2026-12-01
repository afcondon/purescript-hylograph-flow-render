-- | The ranked engine (0.8): the graph in one dimension. One element to a
-- | row, the rows in a topological order down the page, and the edges in a
-- | few narrow lanes beside them, as `git log --graph` draws a history or a
-- | line diagram draws a railway; the other dimension is left to a table
-- | (`Hylograph.Flow.Render.Ranked.Table`), one of its rows to each row
-- | here. Pure, so it runs in node.
-- |
-- | It is the layered engines' companion, not their replacement: a layered
-- | drawing with groups that open is for surveying a structure, this is for
-- | watching a run unfold, and the two lay out one projection keyed by
-- | element, so one can be morphed into the other
-- | (`Hylograph.Flow.Render.Morph`).
-- |
-- | WHAT IT DOES.
-- |
-- | - **Order.** Rows are made of *units*: a node, with the items folded
-- |   into it where items are folded (below). The units are put in an order
-- |   by Kahn's algorithm with a priority. With a key (`ByKey`: a run's
-- |   start times, so the page reads as it happened) the ready unit with the
-- |   least key goes next. Without one (`ByProjection`) the order is taken
-- |   level by level of the open groups: at each level the open groups and
-- |   the loose units are blocks, the blocks are put in order by the edges
-- |   between them, and each open group's members are then ordered inside
-- |   it, so that an open group's members are rows together. Among ready
-- |   units or blocks the one made ready most recently goes next (so a
-- |   chain is followed down, and edges are kept short), then the one
-- |   first by name (a closed group's name being its group's, so that
-- |   closing or opening a group changes no order outside it), then by
-- |   place in the projection. Where the blocks of a level are on a cycle
-- |   (a group that feeds another that feeds it), that level is ordered unit
-- |   by unit, and a group whose members are then not together is drawn as
-- |   one outline for each run of them (as the unfolding engine draws tied
-- |   outlines). A cycle among the units themselves is broken where it is
-- |   met, and the edges that close it are turned back (`Backward`).
-- | - **Lanes.** A *bundle* is the edges leaving one row (an edge turned
-- |   back is a bundle of its own). It is alive across the boundaries from
-- |   under its row to over its last target's, and its edges share one lane
-- |   until each leaves it at its target, as git's do. Choosing lanes is
-- |   colouring these intervals, and greedy by first boundary is optimal
-- |   for the fixed order: a bundle that finds every lane taken meets as
-- |   many bundles alive across its first boundary as there are lanes. A
-- |   bundle takes, where it is free, the lane of a bundle that ends in its
-- |   own row (the line goes straight on), and otherwise the lowest free.
-- | - **Places.** A row's node stands on its bundle's lane; a node with no
-- |   bundle, on the lane of a bundle that ends at it where one does, or on
-- |   the lowest lane nothing passes through it on. Every node is a dot.
-- |   Lanes are `lane` apart, rows `row` apart, and the table
-- |   (`table` broad) stands to the right of the last lane.
-- | - **Routes.** Every edge is a polyline of four points: from the bottom
-- |   of its source down to its lane at the boundary under the source's row,
-- |   down the lane to the boundary over the target's row, and into the top
-- |   of the target. So every edge has one shape, which the morph needs.
-- | - **Groups.** A closed group is one row, as any node. An open group has
-- |   a row of its own for its name, then its members' rows, inside an
-- |   outline as broad as the picture less a step for each depth.
-- | - **Items.** `ItemRows`: an item is a row like any other (the
-- |   bipartite reading, like a ledger). `ItemsFolded`: an item with one
-- |   edge into it, from a step in the same open groups, is folded into
-- |   that step's row (Ulmer's reading, where effects are metadata): a chip
-- |   under the step's dot, its name for the table. A row's chips stand
-- |   side by side from the dot's left, narrower where the lanes have no
-- |   room for them all. Items no step writes (a
-- |   source) keep rows of their own.
-- |
-- | WHAT IT PROMISES. `FlowsForward`, and two promises of its own:
-- | `RanksInOrder` (one element to a row, every edge down the page, the
-- | key's order kept) and `LanesLeast` (as many lanes across a boundary as
-- | bundles alive there). Not `LayersAligned`: a row is its own layer.
-- | It sets no words in its nodes (names are the table's), so a picture
-- | given to it should set none.
module Hylograph.Flow.Render.Ranked
  ( Spacing
  , defaultSpacing
  , Order(..)
  , Items(..)
  , Options
  , defaultOptions
  , ranked
  , rankingOf
  , RowUnit
  , Entry(..)
  , Bundle
  , Plan
  , plan
  , rows
  , TableRow
  , tableRows
  , tableLeft
  , depthsOf
  , lanesDrawn
  , laneCount
  , mostAlive
  , aliveAcross
  , rowWidths
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, maximum)
import Data.Int (toNumber)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Set (Set)
import Data.Set as Set
import Data.Tuple (Tuple(..), fst, snd)
import Hylograph.Flow (ElementKey(..), GroupId(..), ItemId(..), Projection, StepId(..))
import Hylograph.Flow.Render.Engine (Box, Course(..), Direction(..), Engine(..), Layout, Picture, PlacedEdge, PlacedNode, PlacedOutline, Promise(..), Ranking, openPaths)
import Hylograph.Flow.Render.Route (Point, Route(..))

-- | `row`: how tall a row is. `lane`: how far apart two lanes are. `dot`:
-- | a node's side. `chip`: a folded item's side. `margin`: round the
-- | picture. `inset`: how far in an outline stands for each depth.
-- | `table`: the breadth kept to the right of the lanes for the table.
type Spacing =
  { row :: Number
  , lane :: Number
  , dot :: Number
  , chip :: Number
  , margin :: Number
  , inset :: Number
  , table :: Number
  }

defaultSpacing :: Spacing
defaultSpacing = { row: 22.0, lane: 14.0, dot: 8.0, chip: 4.0, margin: 8.0, inset: 3.0, table: 240.0 }

-- | What orders the rows: a key (a run's start times), or the projection
-- | and its edges alone. See the module's header.
data Order
  = ByProjection
  | ByKey (ElementKey -> Number)

-- | Whether an item is a row of its own or folded into its writer's row.
data Items
  = ItemRows
  | ItemsFolded

derive instance Eq Items

instance Show Items where
  show = case _ of
    ItemRows -> "items as rows"
    ItemsFolded -> "items folded"

type Options = { spacing :: Spacing, order :: Order, items :: Items }

defaultOptions :: Options
defaultOptions = { spacing: defaultSpacing, order: ByProjection, items: ItemRows }

-- | The ranked engine.
ranked :: forall wire. Options -> Engine wire
ranked options = Engine
  { name: case options.items of
      ItemRows -> "ranked"
      ItemsFolded -> "ranked, items folded"
  , promises: [ FlowsForward, RanksInOrder ranking, LanesLeast ranking ]
  , layout: laidOut options
  }
  where
  ranking = rankingOf options

-- | What the ranked engine's laws are told: its row height, where its first
-- | row begins, and its key.
rankingOf :: Options -> Ranking
rankingOf options =
  { rowHeight: options.spacing.row
  , top: options.spacing.margin
  , key: case options.order of
      ByKey keyOf -> Just keyOf
      ByProjection -> Nothing
  }

-- | A row's worth of nodes: `lead`, the node on the dot, and `riders`, the
-- | items folded into it (indices in the projection). `path`: the open
-- | groups it is in, outermost first. `name`: what it is ordered by after
-- | the key and the recency (a closed group's is its group's).
type RowUnit = { lead :: Int, riders :: Array Int, path :: Array GroupId, name :: String }

-- | A row: an element's (a unit), or an open group's name.
data Entry
  = Element Int
  | Heading { group :: GroupId, name :: String, depth :: Int, parent :: Maybe GroupId }

-- | The edges leaving one row (or one edge turned back): alive across the
-- | boundaries `first` to `last` (boundary b is under row b), in `lane`.
type Bundle = { row :: Int, first :: Int, last :: Int, lane :: Int, edges :: Array Int, forward :: Boolean }

-- | Everything the layout is made from, for the laws' tests and for the
-- | table. `entries`: the rows in order. `rowOfUnit`, `rowOfNode`: each
-- | unit's and each node's row. `place`: the lane each unit's dot is on.
-- | `turned`: the edges turned back.
type Plan =
  { units :: Array RowUnit
  , unitOfNode :: Array Int
  , entries :: Array Entry
  , rowOfUnit :: Array Int
  , bundles :: Array Bundle
  , place :: Array Int
  , turned :: Set Int
  , lanes :: Int
  }

-- | The rows of a plan, in order.
rows :: Plan -> Array Entry
rows = _.entries

-- | How many lanes a plan's bundles take.
laneCount :: Plan -> Int
laneCount = _.lanes

-- | For each boundary under a row but the last, how many bundles are alive
-- | across it.
aliveAcross :: Plan -> Array Int
aliveAcross found = Array.range 0 (Array.length found.entries - 2) <#> \boundary ->
  Array.length (Array.filter (\bundle -> bundle.first <= boundary && boundary <= bundle.last) found.bundles)

-- | The most bundles alive across any boundary: the least lanes any
-- | drawing of the plan's order can use.
mostAlive :: Plan -> Int
mostAlive found =
  let
    events = found.bundles >>= \bundle -> [ Tuple bundle.first 1, Tuple (bundle.last + 1) (-1) ]
    sorted = Array.sortBy (comparing fst <> comparing snd) events
  in
    (foldl (\acc (Tuple _ change) -> let now = acc.now + change in { now, most: max acc.most now }) { now: 0, most: 0 } sorted).most

-- | How broad each row is drawn, in lanes, as `git log --graph` counts a
-- | commit's line: the lanes of the bundles that come down into it or go
-- | down out of it (alive across the boundary over it or under it), and
-- | the lane its dot is on. A heading's row has no dot.
rowWidths :: Plan -> Array Int
rowWidths found = Array.mapWithIndex
  ( \row entry ->
      let
        passing = Set.fromFoldable (map _.lane (Array.filter (\b -> (b.first <= row - 1 && row - 1 <= b.last) || (b.first <= row && row <= b.last)) found.bundles))
        own = case entry of
          Element unit -> Set.fromFoldable (Array.index found.place unit)
          Heading _ -> Set.empty
      in
        Set.size (passing <> own)
  )
  found.entries

-- | A row of the table beside the lanes: its place down the page and what
-- | it is.
type TableRow = { row :: Int, y :: Number, height :: Number, entry :: Entry, nodes :: Array Int }

-- | The table's rows for a plan at a spacing: one for each row of the
-- | lanes, at the same height.
tableRows :: Spacing -> Plan -> Array TableRow
tableRows spacing found = Array.mapWithIndex
  ( \row entry ->
      { row
      , y: spacing.margin + toNumber row * spacing.row
      , height: spacing.row
      , entry
      , nodes: case entry of
          Element unit -> fromMaybe [] (Array.index found.units unit <#> \u -> [ u.lead ] <> u.riders)
          Heading _ -> []
      }
  )
  found.entries

-- | How many open groups deep a plan's rows go.
depthsOf :: Plan -> Int
depthsOf found = fromMaybe 0 (maximum (found.entries <#> case _ of
  Heading heading -> heading.depth + 1
  Element _ -> 0))

-- | How many lanes a plan's drawing is broad: its bundles' lanes, and any
-- | lane a node with no bundle was put on beyond them; at least one.
lanesDrawn :: Plan -> Int
lanesDrawn found = max 1 (max found.lanes ((fromMaybe (-1) (maximum found.place)) + 1))

-- | Where the table begins: right of the last lane.
tableLeft :: Spacing -> Plan -> Number
tableLeft spacing found = spacing.margin + spacing.inset * toNumber (depthsOf found) + toNumber (lanesDrawn found) * spacing.lane

-- ---------------------------------------------------------------------------
-- The plan
-- ---------------------------------------------------------------------------

-- | The order, the rows and the lanes of a projection under a picture.
plan :: forall wire. Options -> Picture -> Projection wire -> Plan
plan options given projection =
  { units
  , unitOfNode
  , entries
  , rowOfUnit
  , bundles
  , place
  , turned
  , lanes: laneTotal
  }
  where
  nodeCount = Array.length projection.nodes
  indexOfKey :: Map ElementKey Int
  indexOfKey = Map.fromFoldable (Array.reverse (Array.mapWithIndex (\index node -> Tuple node.key index) projection.nodes))

  ends = Array.mapWithIndex (\index edge -> { index, from: fromMaybe (-1) (Map.lookup edge.from indexOfKey), to: fromMaybe (-1) (Map.lookup edge.to indexOfKey) }) projection.edges
  placedEnds = Array.filter (\e -> e.from >= 0 && e.to >= 0) ends

  home = map openPaths given.groups
  pathOf key = maybe [] (\found -> found.pathOf key) home
  pathAt index = fromMaybe [] (Array.index projection.nodes index <#> \node -> pathOf node.key)

  isItem index = case Array.index projection.nodes index <#> _.key of
    Just (ItemKey _) -> true
    _ -> false
  isStep index = case Array.index projection.nodes index <#> _.key of
    Just (StepKey _) -> true
    _ -> false

  -- an item with one edge into it, from a step in the same open groups, is
  -- folded into that step's row
  entering :: Map Int (Array Int)
  entering = Map.fromFoldableWith (<>) (placedEnds <#> \e -> Tuple e.to [ e.from ])
  riderOf :: Map Int Int
  riderOf = case options.items of
    ItemRows -> Map.empty
    ItemsFolded -> Map.fromFoldable $ Array.catMaybes $ Array.range 0 (nodeCount - 1) <#> \index ->
      case Map.lookup index entering of
        Just [ writer ] | isItem index && isStep writer && writer /= index && pathAt writer == pathAt index -> Just (Tuple index writer)
        _ -> Nothing

  nameOf index = case Array.index projection.nodes index of
    Just node -> case node.key of
      StepKey (GroupStep (GroupId group)) -> group
      ItemKey (GroupItem (GroupId group)) -> group
      _ -> node.label
    Nothing -> ""

  leads = Array.filter (\index -> not (Map.member index riderOf)) (Array.range 0 (nodeCount - 1))
  ridersOf = Map.fromFoldableWith (flip (<>)) ((Map.toUnfoldable riderOf :: Array (Tuple Int Int)) <#> \(Tuple rider writer) -> Tuple writer [ rider ])

  units :: Array RowUnit
  units = leads <#> \lead -> { lead, riders: Array.sort (fromMaybe [] (Map.lookup lead ridersOf)), path: pathAt lead, name: nameOf lead }

  unitOfLead = Map.fromFoldable (Array.mapWithIndex (\unit u -> Tuple u.lead unit) units)
  unitOfNode = Array.range 0 (nodeCount - 1) <#> \index ->
    fromMaybe (-1) (Map.lookup (fromMaybe index (Map.lookup index riderOf)) unitOfLead)
  unitAt index = fromMaybe (-1) (Array.index unitOfNode index)

  -- the edges between units, each pair once
  unitEdges :: Array (Tuple Int Int)
  unitEdges = Array.fromFoldable (Set.fromFoldable (Array.mapMaybe (\e -> let { a, b } = { a: unitAt e.from, b: unitAt e.to } in if a /= b && a >= 0 && b >= 0 then Just (Tuple a b) else Nothing) placedEnds))

  keyOfUnit :: Int -> Number
  keyOfUnit unit = case options.order of
    ByKey keyOf -> fromMaybe 0.0 (Array.index units unit >>= \u -> Array.index projection.nodes u.lead <#> \node -> keyOf node.key)
    ByProjection -> 0.0

  nameOfUnit unit = fromMaybe "" (Array.index units unit <#> _.name)

  order :: Array Int
  order = case options.order of
    ByKey _ -> kahn (Array.range 0 (Array.length units - 1)) unitEdges (\unit -> { key: keyOfUnit unit, name: nameOfUnit unit })
    ByProjection -> byLevel 0 (Array.range 0 (Array.length units - 1))

  -- one level of the open groups: blocks in order, then inside each
  byLevel :: Int -> Array Int -> Array Int
  byLevel depth members =
    let
      blockOf unit = case Array.index units unit >>= \u -> Array.index u.path depth of
        Just group -> GroupBlock group
        Nothing -> UnitBlock unit
      blockList = Array.nub (map blockOf members)
      blockIndex = Map.fromFoldable (Array.mapWithIndex (\place block -> Tuple block place) blockList)
      placeOfBlock unit = fromMaybe (-1) (Map.lookup (blockOf unit) blockIndex)
      inside = Set.fromFoldable members
      between = Array.fromFoldable $ Set.fromFoldable $ unitEdges # Array.mapMaybe \(Tuple a b) ->
        if Set.member a inside && Set.member b inside && placeOfBlock a /= placeOfBlock b then Just (Tuple (placeOfBlock a) (placeOfBlock b)) else Nothing
      blockName = case _ of
        GroupBlock (GroupId group) -> group
        UnitBlock unit -> nameOfUnit unit
      membersOf block = Array.filter (\unit -> blockOf unit == block) members
      ordered = kahnStrict (Array.range 0 (Array.length blockList - 1)) between (\place -> { key: 0.0, name: fromMaybe "" (blockName <$> Array.index blockList place) })
    in
      if Array.null members then []
      else case blockList of
        [ GroupBlock _ ] -> byLevel (depth + 1) members
        _ -> case ordered of
          Just placed -> placed >>= \place -> case Array.index blockList place of
            Just block@(GroupBlock _) -> byLevel (depth + 1) (membersOf block)
            Just (UnitBlock unit) -> [ unit ]
            Nothing -> []
          -- the blocks are on a cycle: this level unit by unit
          Nothing -> kahn members (Array.filter (\(Tuple a b) -> Set.member a inside && Set.member b inside) unitEdges) (\unit -> { key: 0.0, name: nameOfUnit unit })

  rowsAndHeadings = foldl
    ( \acc unit ->
        let
          path = fromMaybe [] (Array.index units unit <#> _.path)
          shared = commonPrefix acc.path path
          headings = Array.drop shared path # Array.mapWithIndex \offset group ->
            let depth = shared + offset
            in Heading { group, name: maybe (show group) (\found -> found.nameOf group) home, depth, parent: Array.index path (depth - 1) }
        in
          { path, entries: acc.entries <> headings <> [ Element unit ] }
    )
    { path: [], entries: [] }
    order

  entries = rowsAndHeadings.entries

  rowOfUnit :: Array Int
  rowOfUnit =
    let
      found = Map.fromFoldable (Array.catMaybes (Array.mapWithIndex (\row entry -> case entry of
        Element unit -> Just (Tuple unit row)
        Heading _ -> Nothing) entries))
    in
      Array.range 0 (Array.length units - 1) <#> \unit -> fromMaybe 0 (Map.lookup unit found)

  rowOfIndex index = fromMaybe 0 (Array.index rowOfUnit (unitAt index))

  -- ---- bundles and lanes --------------------------------------------------------
  -- an edge between two rows, forward or turned back
  crossing = placedEnds # Array.mapMaybe \e ->
    let { from, to } = { from: rowOfIndex e.from, to: rowOfIndex e.to }
    in if unitAt e.from == unitAt e.to then Nothing else Just { index: e.index, from, to }
  turned = Set.fromFoldable (map _.index (Array.filter (\e -> e.to < e.from) crossing))
    <> Set.fromFoldable (placedEnds # Array.mapMaybe \e -> if unitAt e.from == unitAt e.to && not (Map.lookup e.to riderOf == Just e.from) then Just e.index else Nothing)

  forwardByRow = Map.fromFoldableWith (<>) (Array.filter (\e -> e.from < e.to) crossing <#> \e -> Tuple e.from [ e ])
  unlaned =
    ((Map.toUnfoldable forwardByRow :: Array (Tuple Int (Array { index :: Int, from :: Int, to :: Int }))) <#> \(Tuple row found) ->
      { row, first: row, last: fromMaybe row (maximum (map _.to found)) - 1, edges: map _.index found, forward: true })
      <> (Array.filter (\e -> e.to < e.from) crossing <#> \e -> { row: e.from, first: e.to - 1, last: e.from, edges: [ e.index ], forward: false })

  -- the lane of a bundle that ends over each row (its last target there)
  endingAt = Map.fromFoldableWith (<>) (Array.filter _.forward unlaned <#> \b -> Tuple (b.last + 1) [ b.row ])

  laned = (foldl assign { busy: Set.empty, free: Set.empty, total: 0, laneOfRow: Map.empty, out: [] } (Array.sortBy (comparing _.first <> comparing _.row) unlaned)).out
    where
    assign state bundle =
      let
        released = release bundle.first state
        wanted = if bundle.forward then Array.mapMaybe (\row -> Map.lookup row released.laneOfRow) (fromMaybe [] (Map.lookup bundle.row endingAt)) else []
        preferred = Array.head (Array.sort (Array.filter (\lane -> Set.member lane released.free) wanted))
        chosen = case preferred of
          Just lane -> { lane, total: released.total }
          Nothing -> case Set.findMin released.free of
            Just lane -> { lane, total: released.total }
            Nothing -> { lane: released.total, total: released.total + 1 }
      in
        { busy: Set.insert (Tuple bundle.last chosen.lane) released.busy
        , free: Set.delete chosen.lane released.free
        , total: chosen.total
        , laneOfRow: if bundle.forward then Map.insert bundle.row chosen.lane released.laneOfRow else released.laneOfRow
        , out: Array.snoc released.out { row: bundle.row, first: bundle.first, last: bundle.last, lane: chosen.lane, edges: bundle.edges, forward: bundle.forward }
        }
    release first state = case Set.findMin state.busy of
      Just found@(Tuple last lane) | last < first -> release first state { busy = Set.delete found state.busy, free = Set.insert lane state.free }
      _ -> state

  bundles = laned
  laneTotal = (fromMaybe (-1) (maximum (map _.lane bundles))) + 1

  forwardLaneOfRow = Map.fromFoldable (Array.mapMaybe (\b -> if b.forward then Just (Tuple b.row b.lane) else Nothing) bundles)

  -- the intervals each lane holds, by first boundary
  byLane :: Map Int (Map Int Int)
  byLane = Map.fromFoldableWith Map.union (bundles <#> \b -> Tuple b.lane (Map.singleton b.first b.last))
  passesThrough lane boundary = case Map.lookup lane byLane >>= Map.lookupLE boundary of
    Just found -> found.value >= boundary
    Nothing -> false

  place :: Array Int
  place = Array.range 0 (Array.length units - 1) <#> \unit ->
    let row = fromMaybe 0 (Array.index rowOfUnit unit)
    in case Map.lookup row forwardLaneOfRow of
      Just lane -> lane
      Nothing ->
        case Array.head (Array.sort (Array.mapMaybe (\from -> Map.lookup from forwardLaneOfRow) (fromMaybe [] (Map.lookup row endingAt)))) of
          Just lane -> lane
          Nothing -> fromMaybe 0 (Array.find (\lane -> not (passesThrough lane (row - 1)) && not (passesThrough lane row)) (Array.range 0 (laneTotal + 1)))

data Block = GroupBlock GroupId | UnitBlock Int

derive instance Eq Block
derive instance Ord Block

commonPrefix :: Array GroupId -> Array GroupId -> Int
commonPrefix a b = go 0
  where
  go at = case Array.index a at, Array.index b at of
    Just x, Just y | x == y -> go (at + 1)
    _, _ -> at

-- | Kahn's order of `ids` by `edges`, the ready id with the least key going
-- | next, then the one made ready most recently, then by name, then by id.
-- | A cycle is broken where it is met: the waiting id first by key and name
-- | is placed, and the edges that close the cycle are turned back.
kahn :: Array Int -> Array (Tuple Int Int) -> (Int -> { key :: Number, name :: String }) -> Array Int
kahn ids edges priority = go { placed: [], done: Set.empty, waiting: waitingAtFirst, ready: Set.fromFoldable (Array.mapMaybe (\id -> if Map.member id waitingAtFirst then Nothing else Just (entry 0 id)) ids) }
  where
  inside = Set.fromFoldable ids
  held = Array.filter (\(Tuple a b) -> a /= b && Set.member a inside && Set.member b inside) edges
  waitingAtFirst = Map.fromFoldableWith (+) (held <#> \(Tuple _ b) -> Tuple b 1)
  onward = Map.fromFoldableWith (<>) (held <#> \(Tuple a b) -> Tuple a [ b ])
  entry recency id = let p = priority id in Tuple p.key (Tuple (negate recency) (Tuple p.name id))
  idOf (Tuple _ (Tuple _ (Tuple _ id))) = id

  go state = case Set.findMin state.ready of
    Just next -> go (placeOne (idOf next) state { ready = Set.delete next state.ready })
    Nothing ->
      if Array.length state.placed == Array.length ids then state.placed
      else case Array.head (Array.sortBy (comparing (\id -> entry 0 id)) (Array.filter (\id -> not (Set.member id state.done)) ids)) of
        Just stuck -> go (placeOne stuck state { waiting = Map.delete stuck state.waiting })
        Nothing -> state.placed

  placeOne id state =
    let
      recency = Array.length state.placed + 1
      released = foldl
        ( \acc target ->
            if Set.member target acc.done then acc
            else case Map.lookup target acc.waiting of
              Just 1 -> acc { waiting = Map.delete target acc.waiting, ready = Set.insert (entry recency target) acc.ready }
              Just count -> acc { waiting = Map.insert target (count - 1) acc.waiting }
              Nothing -> acc
        )
        (state { placed = Array.snoc state.placed id, done = Set.insert id state.done })
        (fromMaybe [] (Map.lookup id onward))
    in
      released

-- | Kahn's order where there is one: nothing where the ids are on a cycle.
kahnStrict :: Array Int -> Array (Tuple Int Int) -> (Int -> { key :: Number, name :: String }) -> Maybe (Array Int)
kahnStrict ids edges priority =
  let
    found = kahn ids edges priority
    placeOf = Map.fromFoldable (Array.mapWithIndex (\place id -> Tuple id place) found)
    backward = Array.any (\(Tuple a b) -> a /= b && fromMaybe 0 (Map.lookup a placeOf) > fromMaybe 0 (Map.lookup b placeOf)) edges
  in
    if backward then Nothing else Just found

-- ---------------------------------------------------------------------------
-- The layout
-- ---------------------------------------------------------------------------

laidOut :: forall wire. Options -> Picture -> Projection wire -> Layout wire
laidOut options given projection =
  { direction: TopDown
  , nodes: placedNodes
  , edges: placedEdges
  , outlines: placedOutlines
  , width
  , height
  }
  where
  spacing = options.spacing
  found = plan options given projection
  rowCount = Array.length found.entries
  depthCount = depthsOf found
  left = spacing.margin + spacing.inset * toNumber depthCount
  width = tableLeft spacing found + spacing.table + spacing.margin + spacing.inset * toNumber depthCount
  height = spacing.margin * 2.0 + toNumber rowCount * spacing.row

  rowTop row = spacing.margin + toNumber row * spacing.row
  middle row = rowTop row + spacing.row / 2.0
  boundaryY boundary = spacing.margin + toNumber (boundary + 1) * spacing.row
  laneX lane = left + toNumber lane * spacing.lane + spacing.lane / 2.0

  unitOf index = fromMaybe (-1) (Array.index found.unitOfNode index)
  rowOfIndex index = fromMaybe 0 (Array.index found.rowOfUnit (unitOf index))
  placeOfIndex index = fromMaybe 0 (Array.index found.place (unitOf index))

  -- a lead is a dot; its riders are chips side by side under it
  boxOf :: Int -> Box
  boxOf index =
    let
      unit = Array.index found.units (unitOf index)
      x = laneX (placeOfIndex index)
      y = middle (rowOfIndex index)
    in
      case unit of
        Just u | u.lead /= index ->
          -- side by side from the dot's left, rightwards, and made
          -- narrower where there are more than the lanes have room for
          let
            count = Array.length u.riders
            at = fromMaybe 0 (Array.elemIndex index u.riders)
            from = x - spacing.dot / 2.0
            room = tableLeft spacing found - from
            step = min (spacing.chip + 1.0) (room / toNumber (max 1 count))
            breadth = max 0.5 (step - 1.0)
          in
            { x: from + toNumber at * step, y: y + spacing.dot / 2.0 + 1.0, width: breadth, height: spacing.chip }
        _ -> { x: x - spacing.dot / 2.0, y: y - spacing.dot / 2.0, width: spacing.dot, height: spacing.dot }

  isLead index = case Array.index found.units (unitOf index) of
    Just u -> u.lead == index
    Nothing -> true

  placedNodes :: Array PlacedNode
  placedNodes = Array.mapWithIndex
    ( \index node ->
        { index
        , node
        , box: boxOf index
        , layer: if isLead index then Just (rowOfIndex index) else Nothing
        , words: Nothing
        , ports: []
        }
    )
    projection.nodes

  indexOfKey :: Map ElementKey Int
  indexOfKey = Map.fromFoldable (Array.reverse (Array.mapWithIndex (\index node -> Tuple node.key index) projection.nodes))

  laneOfEdge :: Map Int Int
  laneOfEdge = Map.fromFoldable (found.bundles >>= \bundle -> bundle.edges <#> \edge -> Tuple edge bundle.lane)

  bottomOf box = { x: box.x + box.width / 2.0, y: box.y + box.height }
  topOf box = { x: box.x + box.width / 2.0, y: box.y }

  placedEdges :: Array (PlacedEdge _)
  placedEdges = Array.catMaybes $ Array.mapWithIndex
    ( \index edge -> do
        from <- Map.lookup edge.from indexOfKey
        to <- Map.lookup edge.to indexOfKey
        let
          source = boxOf from
          target = boxOf to
          start = bottomOf source
          course = if Set.member index found.turned then Backward else Forward
        pure
          { index
          , edge
          , course
          , route: case Map.lookup index laneOfEdge of
              Just lane ->
                let
                  x = laneX lane
                  fromRow = rowOfIndex from
                  toRow = rowOfIndex to
                in
                  line start [ { x, y: boundaryY fromRow }, { x, y: boundaryY (toRow - 1) } ] (topOf target)
              Nothing ->
                -- within one row: into a folded item, or a loop
                if course == Forward then line start [ start, topOf target ] (topOf target)
                else
                  let
                    out = { x: source.x + source.width + spacing.chip, y: start.y + 1.0 }
                  in
                    line start [ out, { x: out.x, y: target.y - 1.0 } ] (topOf target)
          }
    )
    projection.edges

  line :: Point -> Array Point -> Point -> Route
  line from through to = Polyline { from, through, to, jumps: [] }

  -- ---- outlines: one for each run of an open group's rows ---------------------------
  placedOutlines :: Array PlacedOutline
  placedOutlines = Array.sortBy (comparing _.depth <> comparing _.box.y) $ Array.catMaybes $ Array.mapWithIndex
    ( \row entry -> case entry of
        Heading heading ->
          let
            runRows = runFrom heading (row + 1)
            lastRow = fromMaybe row (Array.last runRows)
            members = Array.sort (runRows >>= \r -> case Array.index found.entries r of
              Just (Element unit) -> fromMaybe [] (Array.index found.units unit <#> \u -> [ u.lead ] <> u.riders)
              _ -> [])
            inset = spacing.margin / 2.0 + spacing.inset * toNumber heading.depth
          in
            Just
              { group: heading.group
              , name: heading.name
              , box: { x: inset, y: rowTop row, width: width - 2.0 * inset, height: rowTop (lastRow + 1) - rowTop row }
              , header: spacing.row
              , depth: heading.depth
              , parent: heading.parent
              , members
              }
        Element _ -> Nothing
    )
    found.entries

  -- the rows after a group's heading that are its run: its members' rows
  -- and the headings of groups inside it
  runFrom heading from = go from []
    where
    go row acc = case Array.index found.entries row of
      Just (Element unit) | inGroup unit -> go (row + 1) (Array.snoc acc row)
      Just (Heading inner) | inner.depth > heading.depth -> go (row + 1) (Array.snoc acc row)
      _ -> acc
    inGroup unit = fromMaybe false (Array.index found.units unit <#> \u -> Array.index u.path heading.depth == Just heading.group)
