-- | The unfolding engine: one layout for every cut of a flow, so made that
-- | the layouts of two cuts that differ by one group can be laid side by
-- | side and the reader keeps their place (0.6).
-- |
-- | `Hylograph.Flow.Grouping.collapse` gives the coarser flow for a cut (a
-- | set of closed groups). The Sankey engine lays each such flow out afresh:
-- | its relaxation places every layer again, an open group is given room
-- | for its outline, and a closed group is as broad as what crosses its
-- | boundary, which need not be what its parts are abreast. So nothing can
-- | be promised of the pair. This engine is told the *finest* flow once
-- | (`Whole`: the grouping, and the projection with nothing closed) and
-- | derives from it three things that no cut changes; every cut's layout is
-- | then made of them, and is a function of the cut alone (so closing what
-- | was opened gives back, to the number, the layout there was).
-- |
-- | **1. One order across the flow (`Plan.rank`).** Every node of the
-- | finest flow has a rank, and every group's nodes are a run of
-- | consecutive ranks, a group inside it a run within that run. It is read
-- | once from the Sankey layout of the finest flow (at each level of the
-- | grouping, the groups and the loose nodes by the mean of where that
-- | layout put them). In every cut, the nodes of a tier stand in the order
-- | of their ranks, a closed group at its run; the ribbons on a node's side
-- | stand in the order of the ranks of their other ends, whether they run
-- | forward or are turned back; and the lane of a long ribbon stands just
-- | after the block its source is in, at the level of the innermost group
-- | that holds both its ends. Hence **Ordered**, always: no two nodes of a
-- | tier and no two ribbons at a node change order between any two cuts.
-- |
-- | **2. One breadth for each group (`Plan.breadth`).** A closed group is
-- | as broad as *the most of its inside that is ever abreast*: the heaviest
-- | set of its nodes and inner ribbons no two of which lie on one path (a
-- | maximum-weight antichain of the finest flow, within the group), or
-- | what crosses its boundary one way where that is more. For a chain that
-- | is its throughput, and what the Sankey engine gives. For a group that
-- | holds a spring beside a dead end, or a loop, it is more than its
-- | ribbons, and the bar says so: there is more inside than crosses. An
-- | open group is a *band* of exactly that breadth, in which its parts
-- | stand with no gap between them, a group inside it a band within the
-- | band. Parts in one tier are never on one path, so they fit; hence
-- | **Nested**, for breadth: the parts of an opened group stand in a slot
-- | as broad as its closed bar. (The one case where they do not fit is said
-- | under "What is not kept".)
-- |
-- | **3. One rule for gaps.** `nodeGap` stands between two boxes of a tier
-- | that are in different top-level blocks of the grouping (a top-level
-- | group, open or closed, or a node no group holds), and nothing stands
-- | between two boxes of one block. Two lanes are of one block when their
-- | sources are in one top-level block and their targets in one. No gap
-- | depends on the cut, and an outline takes no room: its name's strip is
-- | in the gap that is there anyway.
-- |
-- | The placing is then a packing with no relaxation in it. The tiers are
-- | the Sankey layout's of the cut's own flow (its layers, its lanes for
-- | long ribbons, its channels for ribbons turned back, its shelf), with
-- | one difference from the Sankey engine: **a node that feeds nothing
-- | stands in the last tier** (that layout's `Justify`), where the Sankey
-- | engine stands it just after what feeds it. The ends of a flow are
-- | commonly one group (its sinks, its fates), and a group whose parts are
-- | in one tier opens Held; left where their feeders put them, the sinks
-- | of a real flow are tiers apart and their group spans the picture. Across
-- | the flow, the top-level blocks are taken in rank order and each is set
-- | as near the start as what stands before it in the tiers it spans
-- | allows. An open group spans every tier from its first part's to its
-- | last's, and nothing else enters its band in any of them.
-- |
-- | So **Held**, where there is room: when a group whose parts are in one
-- | tier opens, the parts take the bar's place exactly and no other box
-- | moves; `Continuity.continuity` says so of the pair, by measuring.
-- |
-- | ## What is not kept
-- |
-- | - **The tiers are the cut's.** Closing a group whose parts are in
-- |   several tiers makes it one node in one tier, so what is downstream
-- |   moves along the flow, and where the group's parts straddled something
-- |   outside it the closed flow has a cycle and a ribbon is turned back.
-- |   Then the pair is not Held, and is Nested only if the band kept its
-- |   place across the flow.
-- | - **A band can be too narrow where a ribbon is turned back.** Two
-- |   parts on one path are never in one tier, unless the path ran through
-- |   a ribbon that this cut turned back. Then a tier of the group can hold
-- |   more than the group's breadth, the band is as broad as it needs, and
-- |   the pair is not Nested. `continuity` reports it; nothing is drawn
-- |   wrong.
-- | - **Words make no room.** A node is as broad as its ribbons (or its
-- |   group's breadth) and nothing else: breadth is data. The engine sets
-- |   no words, so under a picture that gives words it breaks the general
-- |   law `Lettered`; give it none, and let the tree write each label
-- |   beside its node (`Tree.treeLabelled (Beside least)`).
-- | - **A ribbon turned back does not stand below the others** on its
-- |   node, as the Sankey engine has it: it stands where its other end's
-- |   rank puts it, since whether a ribbon is turned back is the cut's.
-- | - **A node no edge touches** is on the shelf, as ever, unless it is a
-- |   member of an open group (then it is in its group's band, with no
-- |   breadth, since nothing passes through it) or a closed group that
-- |   nothing crosses into or out of (then it is in the first tier, as
-- |   broad as the group is).
-- | - **An open group that spans tiers keeps its whole band in each of
-- |   them.** So a part of the group over it that stands in one of those
-- |   tiers stands beside the band, though it may be on one path with what
-- |   is in the band; the group over it can then need more than its
-- |   breadth, and opening it is not Nested. The breadth is exact for a
-- |   group none of whose inner groups, open, spans tiers.
-- |
-- | The engine promises `FlowsForward`, `LayersAligned` and `WidthsCarried`
-- | (a node is *at least* as broad as its broader side), not
-- | `WidthsConserved` (exactly as broad), because of 2.
module Hylograph.Flow.Render.Unfold
  ( Whole
  , Plan
  , plan
  , unfolding
  , unfoldingBy
  , groupBreadth
  , rankOf
  , gathered
  , Part
  , seams
  , heldTo
  , filledTo
  ) where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Foldable (foldl, sum)
import Data.Int (toNumber)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.Number (abs)
import Data.Set (Set)
import Data.Set as Set
import Data.Traversable (for)
import Data.Tuple (Tuple(..))
import DataViz.Layout.Sankey.Lanes (laneOf)
import DataViz.Layout.Sankey.Path (findNode)
import DataViz.Layout.Sankey.Types (Alignment(..), LinkColorMode(..), SankeyConfig, defaultSankeyConfig)
import DataViz.Layout.Sankey.Whole (Sizing(..), WholeLayout, computeWholeLayout)
import Hylograph.Flow (Edge, ElementKey(..), GroupId, ItemId(..), PortName(..), Projection, StepId(..), WireId(..))
import Hylograph.Flow.Grouping (Grouping(..))
import Hylograph.Flow.Render.Engine (Course(..), Direction(..), Engine(..), Layout, Only(..), Picture, Promise(..), Seamed, openPaths, plainPicture)
import Hylograph.Flow.Render.Measures (thresholds)
import Hylograph.Flow.Render.Route (Ink(..), Piece(..), Point, Route(..))
import Hylograph.Flow.Render.Route as Route
import Hylograph.Flow.Render.Sankey (Metrics, Widths(..), stoodOnEnd, widthOf)

-- | The flow whatever the cut: its grouping, and its projection with no
-- | group closed (`project drawing (collapse grouping Set.empty flow)`).
-- | Every projection the engine is then run on must be of the same flow
-- | under the same grouping and drawing, with some groups closed, and the
-- | picture must say which (`Picture.groups`; a picture that tells of no
-- | groups is taken to have none closed, and gets no outlines).
type Whole wire = { grouping :: Array Grouping, finest :: Projection wire }

-- | What no cut changes. `rank`: each node of the finest flow, its place in
-- | the one order. `span`: each group that holds a node, its first and last
-- | rank. `block`: each node's and each group's top-level block, as the
-- | first rank of it. `breadth`: each group's breadth, in pixels.
-- | `levels`: how many levels of group are inside each group. `deepest`:
-- | how many groups deep the grouping goes.
-- | `parts` (0.7): the parts each group opens into (its members and the
-- | groups directly inside it), in the one order. `room` (0.7): the gap
-- | between two tiers along the flow: what the proportion asks for
-- | (`wanted`), what the engine gives (`given`: the same, unless the plan
-- | was held to a length, `heldTo`), and how many tiers the finest flow has.
type Plan =
  { rank :: Map ElementKey Int
  , span :: Map GroupId { lo :: Int, hi :: Int }
  , block :: Map ElementKey Int
  , blockOfGroup :: Map GroupId Int
  , breadth :: Map GroupId Number
  , levels :: Map GroupId Int
  , deepest :: Int
  , parts :: Map GroupId (Array Part)
  , room :: { wanted :: Number, given :: Number, tiers :: Int }
  }

-- | A part of a group: a member, or a group directly inside it. `lo`,
-- | `hi`: its ranks. `breadth`: in pixels, a member's as broad as its
-- | broader side in the finest flow, a group's as broad as it is closed.
-- | `only`: what it does alone, in the finest flow, where it only receives
-- | or only gives (see `Only`).
type Part = { name :: String, lo :: Int, hi :: Int, breadth :: Number, only :: Maybe Only }

-- | The seams of each closed group's bar in a layout (0.7): where the
-- | parts it opens into divide it. Only for a bar whose parts, side by
-- | side, are exactly as broad as it is: then no two of them are ever on
-- | one path, the bar is the parts abreast, and where it opens in its own
-- | tier each part takes the place its seams mark. A group whose parts
-- | follow one another (a chain) is as broad as the broadest of them and
-- | has no seams. A part is marked as only receiving or only giving where
-- | the group itself does both: that is what says "five end here and four
-- | others begin here" of a bar with five on one side and four on the
-- | other.
seams :: forall wire. Plan -> Layout wire -> Array Seamed
seams planned laid = laid.nodes # Array.mapMaybe \n -> do
  group <- groupOfKey n.node.key
  parts <- Map.lookup group planned.parts
  let
    extent = case laid.direction of
      LeftToRight -> n.box.height
      TopDown -> n.box.width
    both = Array.any (\e -> e.edge.from == n.node.key) laid.edges && Array.any (\e -> e.edge.to == n.node.key) laid.edges
    placed = (foldl (\state part -> { at: state.at + part.breadth, found: Array.snoc state.found { name: part.name, from: state.at, to: state.at + part.breadth, only: if both then part.only else Nothing } }) { at: 0.0, found: [] } parts).found
  if Array.length parts >= 2 && abreast extent parts then Just { node: n.index, key: n.node.key, parts: placed } else Nothing

-- | Whether parts side by side come to a breadth, to a millionth of it.
abreast :: Number -> Array Part -> Boolean
abreast extent parts = abs (sum (map _.breadth parts) - extent) <= 1.0e-6 * max 1.0 extent

-- | A plan held to a length (0.7): the gap between tiers is what the
-- | proportion asks for, or as much of it as leaves the finest flow's
-- | picture, and its coarsest, no longer along the flow than `length`, and
-- | never less than the metrics' own gap. `plan.room` then says whether it could be given
-- | (`given < wanted`: it could not).
heldTo :: Direction -> Metrics -> Number -> Plan -> Plan
heldTo direction metrics length planned = planned { room = planned.room { given = max metrics.layerGap (min planned.room.wanted allowed) } }
  where
  extent = case direction of
    LeftToRight -> metrics.nodeBreadth
    TopDown -> metrics.restHeight
  tiers = toNumber planned.room.tiers
  allowed = if planned.room.tiers < 2 then planned.room.wanted else (length - metrics.layerGap - tiers * extent) / (tiers - 1.0)

-- | A plan that uses the length it is given (0.8): as `heldTo`, but the gap
-- | between tiers is as large as leaves the finest flow's picture as long
-- | as `length` along the flow, whatever the proportion asks for (never
-- | less than the metrics' own gap). So the picture is as long as the page
-- | gives it, in every cut (a coarser cut, with fewer tiers, is shorter:
-- | its tiers stand where the finest flow's do).
filledTo :: Direction -> Metrics -> Number -> Plan -> Plan
filledTo direction metrics length planned = planned { room = planned.room { given = max metrics.layerGap allowed } }
  where
  extent = case direction of
    LeftToRight -> metrics.nodeBreadth
    TopDown -> metrics.restHeight
  tiers = toNumber planned.room.tiers
  allowed = if planned.room.tiers < 2 then planned.room.given else (length - metrics.layerGap - tiers * extent) / (tiers - 1.0)

-- | How broad a group is, closed or open, in pixels; nothing for a group
-- | that holds no node of the finest flow.
groupBreadth :: Plan -> GroupId -> Maybe Number
groupBreadth planned group = Map.lookup group planned.breadth

-- | A node's place in the one order: its own rank, or for a closed group's
-- | step or summary the first rank of the group.
rankOf :: Plan -> ElementKey -> Int
rankOf planned key = case groupOfKey key of
  Just group -> maybe top _.lo (Map.lookup group planned.span)
  Nothing -> fromMaybe top (Map.lookup key planned.rank)

groupOfKey :: ElementKey -> Maybe GroupId
groupOfKey = case _ of
  StepKey (GroupStep group) -> Just group
  ItemKey (GroupItem group) -> Just group
  _ -> Nothing

-- | A projection with the parallel ribbons from each closed group made one
-- | (0.7): the edges that leave one closed group's step (or its summary)
-- | for one node become a single edge, in the place of the first of them,
-- | that stands for all their wires (`wires` and `via` end to end, in
-- | order) and names no port.
-- |
-- | `collapse` merges the wires of one item; three members of a closed
-- | group that each lose a little to one sink write three items, and the
-- | closed group then has three ribbons to the sink, side by side, where a
-- | reader expects one: the group lost six, not two three times. Which
-- | member wrote what is the open picture's to say.
-- |
-- | **A width must add.** An edge so gathered is as broad as its parts
-- | together only if the engine's `Widths` reads it so: give a width that
-- | is a sum over the edge's wires (of what each read carries, say), not
-- | one that reads a single wire of it. Run the engine on the gathered
-- | projection and check its layout against the same.
-- |
-- | Only ribbons *from* a closed group are gathered. Ribbons into one
-- | from a single open node are parallel in the open picture too (several
-- | substances between one pair of nodes), and stay apart. A closed group
-- | that sends several substances to one node from *one* member has them
-- | gathered as well, which says less than could be said; telling the two
-- | apart needs a grouping over what wires carry.
gathered :: forall wire. Projection wire -> Projection wire
gathered projection = projection { edges = Array.mapMaybe one (Array.mapWithIndex Tuple projection.edges) }
  where
  fromGroup edge = isJust (groupOfKey edge.from)
  alike a b = a.from == b.from && a.to == b.to
  one (Tuple place edge) =
    if not (fromGroup edge) then Just edge
    else if Array.any (alike edge) (Array.take place projection.edges) then Nothing
    else case Array.filter (alike edge) (Array.drop (place + 1) projection.edges) of
      [] -> Just edge
      others -> Just edge
        { fromPort = Nothing
        , toPort = Nothing
        , via = edge.via <> Array.concatMap _.via others
        , wires = foldl (\all other -> all <> other.wires) edge.wires others
        }

-- | The Sankey layout's configuration: the Sankey engine's, but for where
-- | a node that feeds nothing stands (see the header).
configOf :: Number -> Metrics -> SankeyConfig
configOf extent metrics = (defaultSankeyConfig 1000.0 1000.0)
  { alignment = Justify
  , linkColorMode = StaticColor ""
  , nodeWidth = extent
  , nodePadding = metrics.nodeGap
  , extent = { x0: 0.0, y0: 0.0, x1: 1000.0, y1: 1000.0 }
  }

wholeOf :: Number -> Number -> Metrics -> Array String -> Array { s :: String, t :: String, v :: Number } -> WholeLayout
wholeOf extent shelfHeight metrics names rows = computeWholeLayout
  { sizing: AtScale { pixelsPerUnit: metrics.unit, columnPitch: extent + metrics.layerGap }
  , backEdges: { margin: metrics.nodeGap, gap: metrics.nodeGap / 2.0, reach: metrics.layerGap / 2.0 * 0.9 }
  , shelf: { margin: 2.0 * metrics.nodeGap, minimumColumns: 4, columnPitch: extent + metrics.layerGap, nodeHeight: shelfHeight, rowGap: metrics.nodeGap }
  }
  (\_ _ -> true)
  names
  rows
  (configOf extent metrics)

nameOf :: Int -> String
nameOf i = "node:" <> show i

-- | The edges both of whose ends are nodes, each with its ends' places.
routableOf :: forall wire. Projection wire -> Array { index :: Int, edge :: Edge wire, from :: Int, to :: Int }
routableOf projection = Array.catMaybes $ Array.mapWithIndex
  ( \index edge -> ado
      from <- Map.lookup edge.from indexOf
      to <- Map.lookup edge.to indexOf
      in { index, edge, from, to }
  )
  projection.edges
  where
  indexOf = foldl (\m (Tuple i n) -> if Map.member n.key m then m else Map.insert n.key i m) Map.empty (Array.mapWithIndex Tuple projection.nodes)

-- | Every group over each element the grouping names, outermost first, and
-- | every group's own chain (itself last), whatever is open.
chainsOf :: Array Grouping -> { ofKey :: Map ElementKey (Array GroupId), ofGroup :: Map GroupId (Array GroupId), levels :: Map GroupId Int, children :: Map GroupId (Array Child), names :: Map GroupId String }
chainsOf forest = foldl (walk []) { ofKey: Map.empty, ofGroup: Map.empty, levels: Map.empty, children: Map.empty, names: Map.empty } forest
  where
  walk chain known = case _ of
    Member step -> known { ofKey = Map.insert (StepKey step) chain known.ofKey }
    Holds item -> known { ofKey = Map.insert (ItemKey item) chain known.ofKey }
    whole@(Group group name inner) ->
      foldl (walk (Array.snoc chain group))
        ( known
            { ofGroup = Map.insert group (Array.snoc chain group) known.ofGroup
            , levels = Map.insert group (levelsIn whole - 1) known.levels
            , names = Map.insert group name known.names
            , children = Map.insert group (map childOf inner) known.children
            }
        )
        inner
  childOf = case _ of
    Member step -> Element (StepKey step)
    Holds item -> Element (ItemKey item)
    Group group _ _ -> Inner group
  levelsIn = case _ of
    Group _ _ inner -> 1 + foldl (\most g -> max most (levelsIn g)) 0 inner
    _ -> 0

-- | What a group holds directly: an element, or a group.
data Child = Element ElementKey | Inner GroupId

-- | What no cut changes, read once from the finest flow.
plan :: forall wire. Metrics -> Widths wire -> Whole wire -> Plan
plan metrics widths whole = roomy
  where
  base :: Plan
  base =
    { rank
    , span
    , block: blocks
    , blockOfGroup: Map.mapMaybeWithKey (\_ chain -> Array.head chain >>= \outer -> _.lo <$> Map.lookup outer span) chains.ofGroup
    , breadth: breadths
    , levels: chains.levels
    , deepest: foldl (\most chain -> max most (Array.length chain)) 0 (Map.values chains.ofGroup)
    , parts
    , room: { wanted: metrics.layerGap, given: metrics.layerGap, tiers: 1 }
    }

  blocks = Map.fromFoldable (Array.mapWithIndex (\index node -> Tuple node.key (blockOf (chainAt index) (rankAt index))) fine.nodes)

  -- ---- room along the flow ---------------------------------------------------
  -- The gap between tiers is one number for every cut (or opening a group
  -- would move what is downstream of it, and nothing would be Held). It is
  -- asked to be `thresholds.proportion` times the broadest ribbon any cut
  -- can have, and times the furthest any ribbon of the finest cut travels
  -- across the flow between two tiers.
  --
  -- The broadest ribbon of any cut: closing only gathers, so it is a
  -- ribbon of the finest flow, or everything that goes from one top-level
  -- group to one top-level block.
  blockAt index = fromMaybe index (Array.index fine.nodes index >>= \node -> Map.lookup node.key blocks)
  broadest = metrics.unit * foldl max 0.0
    ( map (\r -> widthOf widths r.edge) routable
        <> Array.fromFoldable (Map.values (foldl (\m r -> if Array.null (chainAt r.from) || blockAt r.from == blockAt r.to then m else Map.insertWith (+) (Tuple (blockAt r.from) (blockAt r.to)) (widthOf widths r.edge) m) Map.empty routable))
    )
  finest = laidOut base LeftToRight metrics widths whole (plainPicture { groups = Just { grouping: whole.grouping, closed: Set.empty } }) fine
  furthest = foldl max 0.0 $ finest.edges >>= \placed -> case placed.course, placed.route of
    Forward, Ribbon ribbon ->
      ( foldl
          ( \state piece -> case piece of
              Curved curve -> { at: curve.to, found: Array.snoc state.found (abs (curve.to.y - state.at.y)) }
              Straight to -> { at: to, found: Array.snoc state.found (abs (to.y - state.at.y)) }
          )
          { at: ribbon.from, found: [] }
          (NonEmptyArray.toArray ribbon.pieces)
      ).found
    _, _ -> []
  wanted = max metrics.layerGap (thresholds.proportion * max broadest furthest)
  -- How many tiers a cut can have: the finest flow's, or the coarsest's
  -- where that is more (every top-level group closed: a group whose parts
  -- stood in several tiers beside other things is then one link of a
  -- longer chain). A cut between the two can have more than either; a
  -- plan held to a length holds those two.
  coarsest = wholeOf metrics.nodeBreadth metrics.restHeight metrics (Array.nub (Array.mapWithIndex (\index _ -> nameOf (blockAt index)) fine.nodes))
    (Array.filter (\row -> row.s /= row.t) (routable <#> \r -> { s: nameOf (blockAt r.from), t: nameOf (blockAt r.to), v: widthOf widths r.edge }))
  tiersOf nodes = 1 + foldl (\most n -> max most n.layer) 0 nodes
  roomy = base { room = { wanted, given: wanted, tiers: max (1 + foldl (\most n -> max most (fromMaybe 0 n.layer)) 0 finest.nodes) (tiersOf coarsest.nodes) } }

  -- ---- the parts of each group -------------------------------------------------
  indexOfKey :: Map ElementKey Int
  indexOfKey = foldl (\m (Tuple index node) -> if Map.member node.key m then m else Map.insert node.key index m) Map.empty (Array.mapWithIndex Tuple fine.nodes)

  onlyOf :: Number -> Number -> Maybe Only
  onlyOf entering leaving =
    if entering > 0.0 && leaving <= 0.0 then Just OnlyReceives
    else if leaving > 0.0 && entering <= 0.0 then Just OnlyGives
    else Nothing

  partOf :: Child -> Maybe Part
  partOf = case _ of
    Element key -> do
      index <- Map.lookup key indexOfKey
      node <- Array.index fine.nodes index
      pure { name: node.label, lo: rankAt index, hi: rankAt index, breadth: metrics.unit * through index, only: onlyOf (fromMaybe 0.0 (Map.lookup index into)) (fromMaybe 0.0 (Map.lookup index outOf)) }
    Inner group -> do
      found <- Map.lookup group span
      breadth <- Map.lookup group breadths
      let
        inside index = Array.elem group (chainAt index)
        entering = sum (Array.filter (\r -> inside r.to && not (inside r.from)) routable <#> \r -> widthOf widths r.edge)
        leaving = sum (Array.filter (\r -> inside r.from && not (inside r.to)) routable <#> \r -> widthOf widths r.edge)
      pure { name: fromMaybe "" (Map.lookup group chains.names), lo: found.lo, hi: found.hi, breadth, only: onlyOf entering leaving }

  parts :: Map GroupId (Array Part)
  parts = map (Array.sortWith _.lo <<< Array.mapMaybe partOf) chains.children

  fine = whole.finest
  chains = chainsOf whole.grouping
  count = Array.length fine.nodes
  routable = routableOf fine

  chainAt :: Int -> Array GroupId
  chainAt index = fromMaybe [] (Array.index fine.nodes index >>= \node -> Map.lookup node.key chains.ofKey)

  -- ---- the one order -----------------------------------------------------------
  rows = routable <#> \r -> { s: nameOf r.from, t: nameOf r.to, v: widthOf widths r.edge }
  free = wholeOf metrics.nodeBreadth metrics.restHeight metrics (Array.mapWithIndex (\index _ -> nameOf index) fine.nodes) rows
  centres :: Map String Number
  centres = Map.fromFoldable (free.nodes <#> \n -> Tuple n.name ((n.y0 + n.y1) / 2.0))

  entries = Array.mapWithIndex (\index _ -> { index, centre: Map.lookup (nameOf index) centres, chain: chainAt index }) fine.nodes

  -- at each level: the loose nodes and the groups, by the mean of where the
  -- free layout put what is in each; what it placed nothing of, last
  ordered :: Int -> Array { index :: Int, centre :: Maybe Number, chain :: Array GroupId } -> Array Int
  ordered depth within = Array.concatMap _.run (Array.sortWith _.key (loose <> clusters))
    where
    loose = Array.filter (\entry -> Array.length entry.chain == depth) within <#> \entry ->
      { key: Tuple (isNothing entry.centre) (Tuple (fromMaybe 0.0 entry.centre) entry.index), run: [ entry.index ] }
    deeper = Array.filter (\entry -> Array.length entry.chain > depth) within
    clusters = Array.nub (Array.mapMaybe (\entry -> Array.index entry.chain depth) deeper) <#> \group ->
      let
        inside = Array.filter (\entry -> Array.index entry.chain depth == Just group) deeper
        found = Array.mapMaybe _.centre inside
        mean = if Array.null found then 0.0 else sum found / toNumber (Array.length found)
      in
        { key: Tuple (Array.null found) (Tuple mean (foldl (\least entry -> min least entry.index) top inside)), run: ordered (depth + 1) inside }

  inOrder = ordered 0 entries
  rankByIndex :: Map Int Int
  rankByIndex = Map.fromFoldable (Array.mapWithIndex (\place index -> Tuple index place) inOrder)
  rankAt index = fromMaybe top (Map.lookup index rankByIndex)

  rank :: Map ElementKey Int
  rank = foldl (\m (Tuple index node) -> if Map.member node.key m then m else Map.insert node.key (rankAt index) m) Map.empty (Array.mapWithIndex Tuple fine.nodes)

  span :: Map GroupId { lo :: Int, hi :: Int }
  span = foldl
    ( \found entry -> foldl
        (\m group -> Map.insertWith (\a b -> { lo: min a.lo b.lo, hi: max a.hi b.hi }) group { lo: rankAt entry.index, hi: rankAt entry.index } m)
        found
        entry.chain
    )
    Map.empty
    entries

  blockOf chain own = fromMaybe own (Array.head chain >>= \outer -> _.lo <$> Map.lookup outer span)

  -- ---- each group's breadth -------------------------------------------------------
  into = foldl (\m r -> Map.insertWith (+) r.to (widthOf widths r.edge) m) Map.empty routable
  outOf = foldl (\m r -> Map.insertWith (+) r.from (widthOf widths r.edge) m) Map.empty routable
  through index = max (fromMaybe 0.0 (Map.lookup index into)) (fromMaybe 0.0 (Map.lookup index outOf))

  -- what each node reaches, itself among them
  next :: Map Int (Array Int)
  next = foldl (\m r -> Map.insertWith (<>) r.from [ r.to ] m) Map.empty routable
  reached :: Map Int (Set Int)
  reached = Map.fromFoldable (Array.range 0 (count - 1) <#> \from -> Tuple from (walk (Set.singleton from) [ from ]))
    where
    walk seen frontier = case Array.uncons frontier of
      Nothing -> seen
      Just { head, tail } ->
        let fresh = Array.filter (\to -> not (Set.member to seen)) (Array.nub (fromMaybe [] (Map.lookup head next)))
        in walk (foldl (flip Set.insert) seen fresh) (tail <> fresh)
  reaches a b = maybe false (Set.member b) (Map.lookup a reached)

  -- deepest groups first, so that a group's breadth is known before the
  -- breadth of the group that holds it
  breadths :: Map GroupId Number
  breadths = foldl (\known group -> maybe known (\found -> Map.insert group found known) (breadthOf known group)) Map.empty
    (map _.group (Array.sortWith (\g -> negate g.depth) ((Map.toUnfoldable chains.ofGroup :: Array (Tuple GroupId (Array GroupId))) <#> \(Tuple group chain) -> { group, depth: Array.length chain })))

  breadthOf :: Map GroupId Number -> GroupId -> Maybe Number
  breadthOf known group =
    let
      inside index = Array.elem group (chainAt index)
      nodes = Array.filter inside (Array.range 0 (count - 1))
      inner = Array.filter (\r -> inside r.from && inside r.to) routable
      entering = sum (Array.filter (\r -> inside r.to && not (inside r.from)) routable <#> \r -> widthOf widths r.edge)
      leaving = sum (Array.filter (\r -> inside r.from && not (inside r.to)) routable <#> \r -> widthOf widths r.edge)
      -- the groups inside this one, each as broad (in units) as it is closed
      within = Array.nub (nodes >>= \index -> Array.drop 1 (Array.dropWhile (_ /= group) (chainAt index))) # Array.mapMaybe \held ->
        Map.lookup held known <#> \pixels -> let its = Array.filter (\index -> Array.elem held (chainAt index)) nodes in { firsts: its, lasts: its, weight: pixels / metrics.unit }
      -- a thing abreast: a node, a ribbon between two of the group's nodes,
      -- or a group inside it, closed
      things = (nodes <#> \index -> { firsts: [ index ], lasts: [ index ], weight: through index })
        <> (inner <#> \r -> { firsts: [ r.from ], lasts: [ r.to ], weight: widthOf widths r.edge })
        <> within
      before a b = Array.any (\last -> Array.any (reaches last) b.firsts) a.lasts
      onOnePath a b = before a b || before b a
      clashes = Array.mapWithIndex (\i a -> Set.fromFoldable (Array.catMaybes (Array.mapWithIndex (\j b -> if i /= j && onOnePath a b then Just j else Nothing) things))) things
      weights = map _.weight things
    in
      if Array.null nodes then Nothing
      else Just (metrics.unit * max (heaviest weights clashes (Set.fromFoldable (Array.range 0 (Array.length things - 1)))) (max entering leaving))

-- | The most weight of a set of things no two of which clash: exact, by
-- | taking or leaving the thing that clashes with most. Quick where the
-- | things are nearly all on one path or nearly all abreast, which a
-- | group's are; it is exponential in between, and a group of some dozens
-- | of nodes tangled every way would want the flow-network method instead.
heaviest :: Array Number -> Array (Set Int) -> Set Int -> Number
heaviest weights clashes = go
  where
  weightOf i = fromMaybe 0.0 (Array.index weights i)
  clashesOf i = fromMaybe Set.empty (Array.index clashes i)
  go left =
    let
      degree i = Set.size (Set.intersection (clashesOf i) left)
      worst = foldl (\found i -> let d = degree i in if d > found.degree then { at: i, degree: d } else found) { at: -1, degree: 0 } (Set.toUnfoldable left :: Array Int)
    in
      if worst.degree == 0 then sum (map weightOf (Set.toUnfoldable left :: Array Int))
      else max (weightOf worst.at + go (Set.difference (Set.delete worst.at left) (clashesOf worst.at))) (go (Set.delete worst.at left))

-- | The unfolding engine for a flow, the flow running the way it is told.
-- | The plan is made once, when the engine is first run.
unfolding :: forall wire. Direction -> Metrics -> Widths wire -> Whole wire -> Engine wire
unfolding direction metrics widths whole = unfoldingBy (plan metrics widths whole) direction metrics widths whole

-- | The same, by a plan already made (`plan`, of the same metrics, widths
-- | and whole).
unfoldingBy :: forall wire. Plan -> Direction -> Metrics -> Widths wire -> Whole wire -> Engine wire
unfoldingBy planned direction metrics widths whole = Engine
  { name: case direction of
      LeftToRight -> "unfolding"
      TopDown -> "unfolding, top-down"
  , promises: [ FlowsForward, LayersAligned, WidthsCarried { pixelsPerUnit: metrics.unit, unitsOf: widthOf widths }, StaysWithin, LiesFlat ]
  , layout: laidOut planned direction metrics widths whole
  }

-- | Where a box stands among those of its level: by `primary`, a rank; a
-- | lane (`kind` 1) after the block whose last rank that is.
type Key = { primary :: Int, kind :: Int, secondary :: Int, tertiary :: Int }

keyOrder :: Key -> Tuple Int (Tuple Int (Tuple Int Int))
keyOrder key = Tuple key.primary (Tuple key.kind (Tuple key.secondary key.tertiary))

-- | A box to be packed: a node, or the lane of a long ribbon. `path`: the
-- | open groups it is in. `cluster`: the top-level blocks it is of (see the
-- | header's rule for gaps). `node`: its place in the projection, for a node.
type Entry = { name :: String, tier :: Int, breadth :: Number, path :: Array GroupId, key :: Key, cluster :: Tuple Int Int, node :: Maybe Int }

data Block
  = Leaf Entry
  | Cluster GroupId Key (Array Block)

type Frame = { group :: GroupId, parent :: Maybe GroupId, depth :: Int, top :: Number, bottom :: Number, first :: Int, last :: Int, members :: Array Int }

type Sized = { first :: Int, last :: Int, breadth :: Number, cluster :: Tuple Int Int, tops :: Array (Tuple String Number), frames :: Array Frame, members :: Array Int }

-- | Worked out with the flow running left to right (x along the flow, y
-- | across it), and stood on end at the last for a top-down layout.
laidOut :: forall wire. Plan -> Direction -> Metrics -> Widths wire -> Whole wire -> Picture -> Projection wire -> Layout wire
laidOut planned direction metrics widths whole given projection = case direction of
  LeftToRight -> flat
  TopDown -> stoodOnEnd flat
  where
  flat =
    { direction: LeftToRight
    , nodes: Array.sortWith _.index (layered <> stood <> shelved)
    , edges: Array.sortWith _.index (forward <> backward)
    , outlines
    , width: lead + trail + chartEnd
    , height: max (bottom + footroom) (if Array.null boxes then foldl (\acc n -> max acc (n.y1 + sink)) 0.0 placed.isolated else placed.extent.y1 + sink)
    }

  closed = maybe Set.empty _.closed given.groups
  home = openPaths { grouping: whole.grouping, closed }
  outlined = isJust given.groups && not (Array.null whole.grouping)

  names = Array.mapWithIndex (\index _ -> nameOf index) projection.nodes
  numberOf :: Map String Int
  numberOf = Map.fromFoldable (Array.mapWithIndex (\index name -> Tuple name index) names)

  routable = routableOf projection
  unitsAt :: Int -> Number
  unitsAt place = maybe 0.0 (\r -> widthOf widths r.edge) (Array.index routable place)
  rows = Array.mapWithIndex (\place r -> { s: nameOf r.from, t: nameOf r.to, v: unitsAt place }) routable
  mentioned = Set.fromFoldable (rows >>= \row -> [ row.s, row.t ])

  keyAt :: Int -> Maybe ElementKey
  keyAt index = _.key <$> Array.index projection.nodes index

  pathAt :: Int -> Array GroupId
  pathAt index = maybe [] home.pathOf (keyAt index)

  rankAt :: Int -> Int
  rankAt index = maybe top (rankOf planned) (keyAt index)

  -- the last rank of the block a node is: its own, or its group's last
  lastRankOf :: ElementKey -> Int
  lastRankOf key = case groupOfKey key of
    Just group -> maybe top _.hi (Map.lookup group planned.span)
    Nothing -> fromMaybe top (Map.lookup key planned.rank)

  blockAt :: Int -> Int
  blockAt index = fromMaybe (rankAt index) do
    key <- keyAt index
    case groupOfKey key of
      Just group -> Map.lookup group planned.blockOfGroup
      Nothing -> Map.lookup key planned.block

  -- ---- the scale along the flow ----------------------------------------------------
  turn = metrics.layerGap / 2.0
  reach = turn * 0.9
  extent = case direction of
    LeftToRight -> metrics.nodeBreadth
    TopDown -> metrics.restHeight
  -- the gap between tiers is the plan's: one for every cut (0.7)
  roomier = metrics { layerGap = planned.room.given }
  pitch = extent + planned.room.given

  -- a node no edge touches that is a member of an open group, or is a
  -- closed group (one that nothing crosses into or out of): in the chart,
  -- at its place in the order, not on the shelf
  strays = Array.filter (\index -> not (Set.member (nameOf index) mentioned) && (not (Array.null (pathAt index)) || isJust (keyAt index >>= groupOfKey))) (Array.range 0 (Array.length names - 1))
  straySet = Set.fromFoldable (map nameOf strays)
  forShelf = Array.filter (\name -> not (Set.member name straySet)) names

  placed :: WholeLayout
  placed = wholeOf extent metrics.restHeight roomier forShelf rows

  boxes = placed.nodes <> placed.waypoints
  turnsBack = not (Array.null placed.backEdges)

  -- ---- how broad each node is ---------------------------------------------------------
  into = foldl (\m (Tuple place r) -> Map.insertWith (+) r.to (unitsAt place) m) Map.empty (Array.mapWithIndex Tuple routable)
  outOf = foldl (\m (Tuple place r) -> Map.insertWith (+) r.from (unitsAt place) m) Map.empty (Array.mapWithIndex Tuple routable)

  breadthAt :: Int -> Number
  breadthAt index =
    let
      sides = metrics.unit * max (fromMaybe 0.0 (Map.lookup index into)) (fromMaybe 0.0 (Map.lookup index outOf))
    in
      case keyAt index of
        Just (StepKey (GroupStep group)) -> max sides (fromMaybe 0.0 (groupBreadth planned group))
        _ -> sides

  -- ---- the boxes, in blocks -------------------------------------------------------------
  -- a stray stands in the first tier its innermost group has anything in
  strayTier :: Int -> Int
  strayTier index =
    let
      path = pathAt index
      beside = placed.nodes # Array.mapMaybe \n -> Map.lookup n.name numberOf >>= \other ->
        if Array.take (Array.length path) (pathAt other) == path then Just n.layer else Nothing
    in
      fromMaybe 0 (Array.head (Array.sort beside))

  nodeEntry :: Int -> Int -> Entry
  nodeEntry tier index =
    { name: nameOf index
    , tier
    , breadth: breadthAt index
    , path: pathAt index
    , key: { primary: rankAt index, kind: 0, secondary: 0, tertiary: index }
    , cluster: Tuple (blockAt index) (blockAt index)
    , node: Just index
    }

  commonPath :: Array GroupId -> Array GroupId -> Array GroupId
  commonPath a b = Array.catMaybes (Array.takeWhile isJust (Array.zipWith (\x y -> if x == y then Just x else Nothing) a b))

  laneEntry :: { name :: String, layer :: Int } -> Maybe Entry
  laneEntry box = do
    lane <- laneOf box.name
    r <- Array.index routable lane.link
    source <- keyAt r.from
    let
      path = commonPath (pathAt r.from) (pathAt r.to)
      -- the block its source is in, at the level of that path
      after = case Array.index (pathAt r.from) (Array.length path) of
        Just group -> maybe top _.hi (Map.lookup group planned.span)
        Nothing -> lastRankOf source
    pure
      { name: box.name
      , tier: box.layer
      , breadth: metrics.unit * unitsAt lane.link
      , path
      , key: { primary: after, kind: 1, secondary: rankAt r.to, tertiary: lane.link }
      , cluster: Tuple (blockAt r.from) (blockAt r.to)
      , node: Nothing
      }

  entries :: Array Entry
  entries =
    Array.mapMaybe (\n -> Map.lookup n.name numberOf <#> nodeEntry n.layer) placed.nodes
      <> Array.mapMaybe (\n -> laneEntry { name: n.name, layer: n.layer }) placed.waypoints
      <> map (\index -> nodeEntry (strayTier index) index) strays

  blocksAt :: Int -> Array Entry -> Array Block
  blocksAt depth within = map _.block (Array.sortWith (keyOrder <<< _.key) (loose <> clusters))
    where
    loose = Array.filter (\entry -> Array.length entry.path == depth) within <#> \entry -> { key: entry.key, block: Leaf entry }
    deeper = Array.filter (\entry -> Array.length entry.path > depth) within
    clusters = Array.nub (Array.mapMaybe (\entry -> Array.index entry.path depth) deeper) <#> \group ->
      let key = { primary: maybe top _.lo (Map.lookup group planned.span), kind: 0, secondary: 0, tertiary: 0 }
      in { key, block: Cluster group key (blocksAt (depth + 1) (Array.filter (\entry -> Array.index entry.path depth == Just group) deeper)) }

  -- ---- the packing ----------------------------------------------------------------------
  -- The pieces of one level in order, each as near the start as what is
  -- before it in the tiers it spans allows. Tops are from the level's own
  -- start; a run's parts and frames are from the run's.
  --
  -- A piece is a node, a lane, or one *run* of an open group (0.7): the
  -- group's parts that stand in tiers next to one another. A group whose
  -- parts are all in one run is one piece, a band as broad as the group is
  -- closed, as since 0.6. A group whose parts stand in separate runs, with
  -- tiers between in which it has nothing, is a piece for each run, each
  -- only as broad as what is in it, and nothing is kept for the group in
  -- the tiers between: a stranger may stand there. Every piece of a level
  -- is still taken in the one order, so in each tier the boxes stand in the
  -- order of their ranks, whatever the cut: order is kept, and what is
  -- given up is the one band.
  packed :: Boolean -> Array Sized -> { tops :: Array (Tuple String Number), frames :: Array Frame, bottom :: Number, first :: Int, last :: Int, members :: Array Int }
  packed atTop pieces =
    let
      step state sized =
        let
          tiers = Array.range sized.first sized.last
          start = foldl
            ( \most tier -> case Map.lookup tier state.skyline of
                Just under -> max most (under.bottom + (if atTop && under.cluster /= sized.cluster then metrics.nodeGap else 0.0))
                Nothing -> most
            )
            0.0
            tiers
          end = start + sized.breadth
        in
          { skyline: foldl (\skyline tier -> Map.insert tier { bottom: end, cluster: sized.cluster } skyline) state.skyline tiers
          , tops: state.tops <> map (\(Tuple name at) -> Tuple name (at + start)) sized.tops
          , frames: state.frames <> map (\frame -> frame { top = frame.top + start, bottom = frame.bottom + start }) sized.frames
          , bottom: max state.bottom end
          , first: min state.first sized.first
          , last: max state.last sized.last
          , members: state.members <> sized.members
          }
      done = foldl step { skyline: Map.empty, tops: [], frames: [], bottom: 0.0, first: top, last: -1, members: [] } pieces
    in
      { tops: done.tops, frames: done.frames, bottom: done.bottom, first: done.first, last: done.last, members: done.members }

  -- the pieces a block is: one, or for an open group one for each run
  piecesOf :: Maybe GroupId -> Int -> Block -> Array Sized
  piecesOf parent depth = case _ of
    Leaf entry -> [ { first: entry.tier, last: entry.tier, breadth: entry.breadth, cluster: entry.cluster, tops: [ Tuple entry.name 0.0 ], frames: [], members: Array.fromFoldable entry.node } ]
    Cluster group key within ->
      let
        runs = runsAmong (within >>= piecesOf (Just group) (depth + 1))
        one = Array.length runs == 1
      in
        runs <#> \run ->
          let
            inner = packed false run
            breadth = if one then max inner.bottom (fromMaybe 0.0 (groupBreadth planned group)) else inner.bottom
          in
            { first: inner.first
            , last: inner.last
            , breadth
            , cluster: Tuple key.primary key.primary
            , tops: inner.tops
            , frames: [ { group, parent, depth, top: 0.0, bottom: breadth, first: inner.first, last: inner.last, members: Array.sort inner.members } ] <> inner.frames
            , members: inner.members
            }

  -- pieces sorted into runs of tiers next to one another, the runs in
  -- order along the flow, the pieces of each in the order they came in
  runsAmong :: Array Sized -> Array (Array Sized)
  runsAmong pieces =
    let
      spans = foldl
        ( \found piece -> case Array.unsnoc found of
            Just { init, last } | piece.first <= last.last + 1 -> Array.snoc init last { last = max last.last piece.last }
            _ -> Array.snoc found { first: piece.first, last: piece.last }
        )
        []
        (Array.sortWith _.first pieces)
    in
      spans <#> \run -> Array.filter (\piece -> piece.first >= run.first && piece.last <= run.last) pieces

  -- room before the first block and after the last, for the outline of a
  -- top-level group: there whether or not a group is open, so that opening
  -- one moves nothing. Left to right the name's strip is across the flow,
  -- in the gap between blocks; top-down it is along it, before the first row
  strip = case direction of
    LeftToRight -> min given.outline.header (0.7 * metrics.nodeGap)
    TopDown -> min given.outline.padding (0.2 * metrics.nodeGap)
  foot = min given.outline.padding (0.2 * metrics.nodeGap)
  headroom = if outlined then strip else 0.0
  footroom = if outlined then foot else 0.0

  settled = packed true (blocksAt 0 entries >>= piecesOf Nothing 0)
  bottom = headroom + settled.bottom

  tops :: Map String Number
  tops = Map.fromFoldable (settled.tops <#> \(Tuple name at) -> Tuple name (at + headroom))

  topOf :: String -> Number
  topOf name = fromMaybe 0.0 (Map.lookup name tops)

  -- how far what is under the chart (channels, shelf) has moved
  sink :: Number
  sink =
    if Array.null boxes then (if Array.null strays then 0.0 else bottom + footroom + 2.0 * metrics.nodeGap)
    else bottom + footroom - placed.chart.y1

  -- ---- the margins along the flow -------------------------------------------------------
  deepest = max 1 planned.deepest
  across = max 0.0 (min given.outline.padding ((turn - 2.0) / toNumber deepest))
  along :: { padding :: Number, header :: Number }
  along =
    let
      asked = 2.0 * given.outline.padding + given.outline.header
      room = max 0.0 ((metrics.layerGap - 4.0) / toNumber deepest)
      share = if asked <= room || asked <= 0.0 then 1.0 else room / asked
    in
      { padding: given.outline.padding * share, header: given.outline.header * share }

  -- how far the chart reaches along the flow, before the margins
  chartEnd :: Number
  chartEnd = foldl max (foldl (\acc n -> max acc n.x1) placed.chart.x1 placed.isolated) (strays <#> \index -> toNumber (strayTier index) * pitch + extent)

  -- room for the turns of the ribbons turned back, so that every one of
  -- them is inside the picture (the law `Within`, which since 0.7 is a
  -- law of routes too): before the first tier for a turn into a node,
  -- after the last for a turn out of one
  backLead = foldl (\most routed -> max most (outreach routed.backEdge.index - routed.backEdge.x1)) 0.0 placed.backEdges
  backTrail = foldl (\most routed -> max most (routed.backEdge.x0 + outreach routed.backEdge.index - chartEnd)) 0.0 placed.backEdges

  lead = max backLead case direction of
    LeftToRight -> turn
    TopDown -> max (if turnsBack then turn else 0.0) (if outlined then toNumber deepest * (along.padding + along.header) + 2.0 else 0.0)
  trail = max backTrail case direction of
    LeftToRight -> turn
    TopDown -> max (if turnsBack then turn else 0.0) (if outlined then toNumber deepest * along.padding + 2.0 else 0.0)

  -- ---- nodes -------------------------------------------------------------------------------
  inLayers = Map.fromFoldable (placed.nodes <#> \n -> Tuple n.name n)
  onShelf = Map.fromFoldable (placed.isolated <#> \n -> Tuple n.name n)

  layered = Array.catMaybes $ Array.mapWithIndex
    ( \index node -> Map.lookup (nameOf index) inLayers <#> \n ->
        { index
        , node
        , box: { x: n.x0 + lead, y: topOf n.name, width: n.x1 - n.x0, height: breadthAt index }
        , layer: Just n.layer
        , words: Nothing
        , ports: []
        }
    )
    projection.nodes

  stood = strays # Array.mapMaybe \index -> Array.index projection.nodes index <#> \node ->
    { index
    , node
    , box: { x: toNumber (strayTier index) * pitch + lead, y: topOf (nameOf index), width: extent, height: breadthAt index }
    , layer: Just (strayTier index)
    , words: Nothing
    , ports: []
    }

  shelved = Array.catMaybes $ Array.mapWithIndex
    ( \index node -> Map.lookup (nameOf index) onShelf <#> \n ->
        { index, node, box: { x: n.x0 + lead, y: n.y0 + sink, width: n.x1 - n.x0, height: n.y1 - n.y0 }, layer: Nothing, words: Nothing, ports: [] }
    )
    projection.nodes

  -- ---- outlines ------------------------------------------------------------------------------
  groupName :: GroupId -> String
  groupName = home.nameOf

  outlines = if not outlined then [] else settled.frames <#> \frame ->
    let
      within = toNumber (fromMaybe 0 (Map.lookup frame.group planned.levels) + 1)
      before = case direction of
        LeftToRight -> across * within
        TopDown -> (along.padding + along.header) * within
      after = case direction of
        LeftToRight -> across * within
        TopDown -> along.padding * within
      -- across the flow only a top-level group has room about its band
      above = if frame.depth == 0 then strip else 0.0
      below = if frame.depth == 0 then foot else 0.0
    in
      { group: frame.group
      , name: groupName frame.group
      , box:
          { x: toNumber frame.first * pitch + lead - before
          , y: frame.top + headroom - above
          , width: toNumber (frame.last - frame.first) * pitch + extent + before + after
          , height: frame.bottom - frame.top + above + below
          }
      , header: case direction of
          LeftToRight -> above
          TopDown -> along.header
      , depth: frame.depth
      , parent: frame.parent
      , members: frame.members
      }

  -- ---- edges -----------------------------------------------------------------------------------
  breadthOfEdge :: Int -> Number
  breadthOfEdge place = metrics.unit * unitsAt place

  -- where each ribbon's middle is on a side of each node: the ribbons of
  -- a side from the node's start, in the order of their other ends' ranks
  --
  -- On a closed group's bar that has seams (0.7; `seams`), a ribbon stands
  -- in the part it belongs to, where that can be had without changing the
  -- order: every ribbon of the side is of one part (its wires name the
  -- member, `MemberPort`), and the order of the ranks is the order of the
  -- parts. Then each ribbon stands no nearer the bar's start than its
  -- part's seam. So the five that end in one part and the four that begin
  -- in another do not stand level with one another, as if four of the five
  -- had passed through.
  stacked :: Boolean -> ({ from :: Int, to :: Int, edge :: Edge wire, index :: Int } -> Int) -> ({ from :: Int, to :: Int, edge :: Edge wire, index :: Int } -> Int) -> Map Int Number
  stacked leaving own other = Map.fromFoldable $ Array.concat $
    Array.groupAllBy (comparing _.node) (Array.mapWithIndex (\place r -> { place, node: own r, order: Tuple (rankAt (other r)) place, part: partAt leaving (own r) r.edge }) routable) <#> \side ->
      let
        inOrder = Array.sortWith _.order (NonEmptyArray.toArray side)
        start = topOf (nameOf (NonEmptyArray.head side).node)
        seamsAt = seamStarts (NonEmptyArray.head side).node
        found = Array.mapMaybe _.part inOrder
        byPart = Array.length found == Array.length inOrder && found == Array.sort found
        least e = if byPart then fromMaybe 0.0 (e.part >>= Array.index seamsAt) else 0.0
      in
        (foldl (\state e -> let from = max state.at (least e) in { at: from + breadthOfEdge e.place, found: Array.snoc state.found (Tuple e.place (start + from + breadthOfEdge e.place / 2.0)) }) { at: 0.0, found: [] } inOrder).found

  -- where each part of a closed group's bar begins, from the bar's start;
  -- none for a node that is no such bar, or whose parts are not abreast
  seamStarts :: Int -> Array Number
  seamStarts index = fromMaybe [] do
    group <- keyAt index >>= groupOfKey
    parts <- Map.lookup group planned.parts
    if Array.length parts >= 2 && abreast (breadthAt index) parts then Just (foldl (\state part -> { at: state.at + part.breadth, found: Array.snoc state.found state.at }) { at: 0.0, found: [] } parts).found else Nothing

  -- the one part of a closed group's bar that an edge's end at it belongs
  -- to: nothing where its wires name no member, or members of two parts
  partAt :: Boolean -> Int -> Edge wire -> Maybe Int
  partAt leaving index edge = do
    group <- keyAt index >>= groupOfKey
    parts <- Map.lookup group planned.parts
    let
      members = Array.nub $ NonEmptyArray.toArray edge.wires # Array.mapMaybe \wire -> case wire.id of
        Writes (GroupStep at) (MemberPort member _) _ | leaving && at == group -> Just member
        Reads _ (GroupStep at) (MemberPort member _) | not leaving && at == group -> Just member
        _ -> Nothing
      found = Array.nub (members <#> \member -> Map.lookup (StepKey member) planned.rank >>= \rank -> Array.findIndex (\part -> part.lo <= rank && rank <= part.hi) parts)
    case found of
      [ Just part ] -> Just part
      _ -> Nothing

  leavingAt :: Map Int Number
  leavingAt = stacked true _.from _.to
  enteringAt :: Map Int Number
  enteringAt = stacked false _.to _.from

  -- the middle of ribbon `place` on a box of its route
  middleOn :: Map Int Number -> Int -> String -> Number
  middleOn side place name = case laneOf name of
    Just _ -> topOf name + breadthOfEdge place / 2.0
    Nothing -> fromMaybe 0.0 (Map.lookup place side)

  shift :: Point -> Point
  shift p = { x: p.x + lead, y: p.y }

  forward = Array.catMaybes $ Array.mapWithIndex
    ( \place (Tuple r route) -> do
        spans <- for route.segments \link -> ado
          source <- findNode boxes link.sourceIndex
          target <- findNode boxes link.targetIndex
          in { from: shift { x: source.x1, y: middleOn leavingAt place source.name }, to: shift { x: target.x0, y: middleOn enteringAt place target.name } }
        pieces <- NonEmptyArray.fromArray (interleave (map (\s -> curve s.from s.to) spans) (Array.zipWith (\a b -> curve a.to b.from) spans (Array.drop 1 spans)))
        start <- Array.head spans
        edge <- Array.index projection.edges r.index
        pure
          { index: r.index
          , edge
          , route: Ribbon { from: start.from, pieces, breadth: breadthOfEdge place, ink: inkOf place }
          , course: Forward
          }
    )
    (Array.zip routable placed.routes)

  curve :: Point -> Point -> Piece
  curve from to = let middle = (from.x + to.x) / 2.0 in Curved { leaving: { x: middle, y: from.y }, arriving: { x: middle, y: to.y }, to }

  -- a ribbon too thin to see is drawn at a least breadth, not to scale
  -- (the one exception to breadth being data: `Laws.notToScale`)
  inkOf :: Int -> Ink
  inkOf place = case widths of
    Plain -> Hairline metrics.hairline
    Sankey _ -> if breadthOfEdge place < thresholds.hair then Least thresholds.hair else Band

  -- the radius of the four turns of a ribbon turned back (0.8): `reach`,
  -- as far as the room down to its channel allows, and never less than
  -- half its breadth and a pixel, so that its stroke never folds over
  -- itself on the inside of a turn (`LiesFlat`). Until 0.8 it was two
  -- cubic loops whose controls stood out 0.7 of its breadth, which folded
  -- wherever the drop to its channel was more than about one and a half
  -- times its breadth
  turnOf :: Int -> Number -> Number
  turnOf place room = max (breadthOfEdge place / 2.0 + 1.0) (min reach (room / 2.0))

  -- how far its ink can then reach beyond a node's side: its largest turn,
  -- and half its breadth
  outreach :: Int -> Number
  outreach place = max (breadthOfEdge place / 2.0 + 1.0) reach + max (breadthOfEdge place) thresholds.hair / 2.0 + 1.0

  interleave :: forall a. Array a -> Array a -> Array a
  interleave xs ys = Array.concat (Array.zipWith (\x y -> [ x, y ]) xs ys) <> Array.drop (Array.length ys) xs

  backward = placed.backEdges # Array.mapMaybe \routed -> do
    r <- Array.index routable routed.backEdge.index
    edge <- Array.index projection.edges r.index
    let
      start = shift { x: routed.backEdge.x0, y: fromMaybe 0.0 (Map.lookup routed.backEdge.index leavingAt) }
      end = shift { x: routed.backEdge.x1, y: fromMaybe 0.0 (Map.lookup routed.backEdge.index enteringAt) }
      channel = routed.channel + sink
      line = Route.turnedBack { from: start, to: end, under: channel, radius: turnOf routed.backEdge.index (channel - max start.y end.y) }
    pure
      { index: r.index
      , edge
      , route: Ribbon
          { from: line.from
          , pieces: line.pieces
          , breadth: breadthOfEdge routed.backEdge.index
          , ink: inkOf routed.backEdge.index
          }
      , course: Backward
      }
