-- | What any layout engine makes, and an engine as a value.
-- |
-- | In 0.2 the renderer had one layout, the Sankey layout, and its types
-- | were that layout's: a `Layout` was what `layout` returned, a picture
-- | held Sankey `Metrics` and `Widths`, and the laws asserted Sankey facts.
-- | A trial that drew the same flows with a second engine had to pass its result off as a Sankey layout. This module
-- | is the layout result with the Sankey layout taken out of it, so that the
-- | tree draws a `Layout` and the laws and measures read one without
-- | knowing which engine made it.
-- |
-- | It is designed for three engines and no others: the Sankey layout
-- | (`Hylograph.Flow.Render.Sankey`), `layered-layout` (ports, right-angled
-- | routes, no widths; its adapter lives outside this package,
-- | which must not depend on it), and Stemma, a rewrite of Graphviz dot
-- | (clusters, splines, ranks, top-down by default).
-- |
-- | THE DECISIONS, each with its reason.
-- |
-- | - **A route is data** (`Hylograph.Flow.Render.Route`), and a placed
-- |   edge has no `path`, `start`, `end`, `width` or `stroke` of its own:
-- |   each is read from the route (`Route.svgPath`, `Route.start`, …), so
-- |   none can disagree with it.
-- | - **Ports are placed on nodes** (`PlacedNode.ports`). A placed port is
-- |   which port (its name, and whether it is one of the node's inputs or
-- |   its outputs: a step may have an input and an output of one name), the
-- |   side of the box it is on, and how far along that side: so it is on
-- |   the box's boundary by construction, and `portPoint` says where. An
-- |   engine places the ports it gives a place to and no others: the Sankey
-- |   layout stacks a node's edges by where they go, not by port, and
-- |   places none. Whether an edge meets a port is not a field of the edge:
-- |   the edge already names its ports (`Edge.fromPort`, `Edge.toPort`, the
-- |   core's), and the law is that where the node has that port placed the
-- |   route ends there.
-- | - **`direction` is the layout's**, not the tree's or the caller's: the
-- |   engine knows which way it ran. The laws read "forward" and "aligned"
-- |   by it, and the tree sets a node's words by it.
-- | - **`layer` stays a `Maybe`.** It is the layer (dot's rank) the engine
-- |   put a node in *of the whole picture*, and some placed nodes have
-- |   none: the Sankey layout's shelf of nodes no edge touches, and every
-- |   node of a layout made of several layerings (`layered-layout` run once
-- |   for each open group). Both are real, so the case is not designed
-- |   out; what is designed out is a layer that means something only
-- |   within a part of the picture.
-- | - **An engine is a value** (`Engine`): a name, the function, and what
-- |   it promises. A `Picture` is what every engine is told beside the
-- |   projection: what is written in a node, and which groups are open.
-- |   What only one engine can be told (the Sankey layout's `Metrics` and
-- |   `Widths`, the other's spacings) is that engine's own configuration,
-- |   given where the engine is made (`sankey metrics widths`), and is not
-- |   in `Picture`. Node breadth is among those: an engine may size a node
-- |   as it likes, and the law about words reads the breadth a node was
-- |   given from its own box.
-- | - **Promises are a closed ADT** (`Promise`), one constructor for each
-- |   law that holds of some engines and not of all. A promise carries what
-- |   its law needs and no layout holds: `WidthsConserved` carries the scale
-- |   and the edge's quantity. `Hylograph.Flow.Render.Laws` checks the
-- |   general laws of every layout and, of an engine's layout, exactly the
-- |   laws it promises: an engine that does not conserve widths is not
-- |   asked to, so nothing has to be suppressed.
-- | - **A caller may fix a node** (`Picture.fixed`, since 0.4): its size,
-- |   and where its ports are. Until 0.4 an engine sized every node itself
-- |   (from its words, or from what its edges carry), which is right for a
-- |   box and a name and wrong for a node whose inside the caller draws
-- |   (a table of rows: only the caller knows how tall it is, and how far
-- |   down its side each row stands). A fixed node is a size and placed
-- |   ports, the same `PlacedPort` an engine makes, so the general law that
-- |   a route meets a placed port needs nothing new to hold the engine to
-- |   the caller's places. Keeping the fix is a promise (`KeepsFixed`) and
-- |   not a general law: an engine whose node sizes are its whole method
-- |   (the Sankey layout's, which are the widths) cannot keep it, and is
-- |   not asked to.
module Hylograph.Flow.Render.Engine
  ( Box
  , Direction(..)
  , Side(..)
  , PortFlow(..)
  , PlacedPort
  , portPoint
  , Course(..)
  , PlacedNode
  , PlacedEdge
  , PlacedOutline
  , runsOf
  , runAt
  , Only(..)
  , Seamed
  , Layout
  , Groups
  , OutlineMetrics
  , defaultOutline
  , FixedNode
  , Picture
  , plainPicture
  , openPaths
  , Conservation
  , Scaling
  , scaledBreadth
  , Ranking
  , rowOfBox
  , Promise(..)
  , Engine(..)
  , run
  , engineName
  , promises
  , module Exports
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Int as Int
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Number (isFinite)
import Data.Set (Set)
import Data.Set as Set
import Hylograph.Flow (Edge, ElementKey(..), GroupId(..), ItemId(..), Node, PortName, Projection, StepId(..))
import Hylograph.Flow.Grouping (Grouping(..))
import Hylograph.Flow.Render.Route (Point, Route)
import Hylograph.Flow.Render.Route (Point) as Exports
import Hylograph.Flow.Render.Text (Lettering, SetWords, Words, defaultLettering)

type Box = { x :: Number, y :: Number, width :: Number, height :: Number }

-- | Which way the flow runs in a layout: its layers are columns
-- | (`LeftToRight`) or rows (`TopDown`).
data Direction = LeftToRight | TopDown

derive instance Eq Direction

instance Show Direction where
  show = case _ of
    LeftToRight -> "LeftToRight"
    TopDown -> "TopDown"

-- | A side of a box.
data Side = LeftSide | RightSide | TopSide | BottomSide

derive instance Eq Side
derive instance Ord Side

instance Show Side where
  show = case _ of
    LeftSide -> "LeftSide"
    RightSide -> "RightSide"
    TopSide -> "TopSide"
    BottomSide -> "BottomSide"

-- | Which of a node's ports a name is among: its `inputs` or its `outputs`.
data PortFlow = Input | Output

derive instance Eq PortFlow
derive instance Ord PortFlow

instance Show PortFlow where
  show = case _ of
    Input -> "Input"
    Output -> "Output"

-- | A port with a place. `along`: how far along `side` it is, in pixels
-- | from the side's top (a left or right side) or its left end (a top or
-- | bottom side).
type PlacedPort = { name :: PortName, flow :: PortFlow, side :: Side, along :: Number }

-- | Where on the picture a port of a box is.
portPoint :: Box -> PlacedPort -> Point
portPoint box port = case port.side of
  LeftSide -> { x: box.x, y: box.y + port.along }
  RightSide -> { x: box.x + box.width, y: box.y + port.along }
  TopSide -> { x: box.x + port.along, y: box.y }
  BottomSide -> { x: box.x + port.along, y: box.y + box.height }

-- | `Forward`: with the flow. `Backward`: an edge the engine turned back to
-- | close a cycle (a scan reading what it wrote).
data Course = Forward | Backward

derive instance Eq Course

instance Show Course where
  show = case _ of
    Forward -> "Forward"
    Backward -> "Backward"

-- | `index`: the node's place in the projection. `layer`: its layer in the
-- | whole picture, where the engine gave it one (see the module's header).
-- | `words`: what is written in it, as set, where the picture said
-- | (`Picture.words`); `Nothing` where it did not. `ports`: the ports the
-- | engine gave a place; none for an item, which has none.
type PlacedNode =
  { index :: Int
  , node :: Node
  , box :: Box
  , layer :: Maybe Int
  , words :: Maybe SetWords
  , ports :: Array PlacedPort
  }

-- | `index`: the edge's place in the projection. `edge`: the projection's
-- | own, with the wires it stands for, so what is known of a wire can be
-- | shown on it. `route`: the line it is drawn along, from its source to
-- | its target.
type PlacedEdge wire =
  { index :: Int
  , edge :: Edge wire
  , route :: Route
  , course :: Course
  }

-- | An open group's outline. Since 0.7 a group may have more than one: see
-- | `runsOf`. `name`: the group's, from the grouping.
-- | `header`: the height of the strip at the top of `box` that is kept for
-- | the name. `depth`: how many outlines it is inside; `parent`: the
-- | nearest. `members`: the indices of the nodes inside it, however deep.
type PlacedOutline =
  { group :: GroupId
  , name :: String
  , box :: Box
  , header :: Number
  , depth :: Int
  , parent :: Maybe GroupId
  , members :: Array Int
  }

-- | The outlines of a layout, each with which of its group's it is: 0 for
-- | the first in the layout's order, 1 for the next of the same group, and
-- | so on (0.7). An engine that draws a group whose members stand in
-- | separate runs of tiers as tied outlines (the unfolding engine) gives
-- | the group one outline for each run, in order along the flow; every
-- | other engine gives each group one, and every run is 0.
runsOf :: Array PlacedOutline -> Array { run :: Int, outline :: PlacedOutline }
runsOf outlines = Array.mapWithIndex (\place outline -> { run: Array.length (Array.filter (\earlier -> earlier.group == outline.group) (Array.take place outlines)), outline }) outlines

-- | A group's outline for one of its runs, if it has that many.
runAt :: GroupId -> Int -> Array PlacedOutline -> Maybe PlacedOutline
runAt group run outlines = Array.index (Array.filter (\outline -> outline.group == group) outlines) run

-- | What a part of a closed group does at the group's boundary, where it
-- | does only one thing: it only receives (a dead end), or only gives (a
-- | spring).
data Only = OnlyReceives | OnlyGives

derive instance Eq Only

instance Show Only where
  show = case _ of
    OnlyReceives -> "OnlyReceives"
    OnlyGives -> "OnlyGives"

-- | A closed group's bar with its seams (0.7): the parts the group opens
-- | into, where they stand side by side and together are exactly as broad
-- | as the bar. `node`: the bar's index in the layout. Each part is from
-- | `from` to `to` across the flow, measured from the bar's start; `only`
-- | is said where the bar itself both receives and gives and the part does
-- | one of them alone.
type Seamed = { node :: Int, key :: ElementKey, parts :: Array { name :: String, from :: Number, to :: Number, only :: Maybe Only } }

-- | Nodes and edges in the projection's order. An edge with an end that is
-- | no node of the projection has no place and is left out (`project` makes
-- | none). Outlines outermost first, so drawn in order an outline is over
-- | the one that holds it; none unless the picture told of groups.
type Layout wire =
  { direction :: Direction
  , nodes :: Array PlacedNode
  , edges :: Array (PlacedEdge wire)
  , outlines :: Array PlacedOutline
  , width :: Number
  , height :: Number
  }

-- | The grouping, and the groups that are closed: what `collapse` was given
-- | to make the flow that was projected. Every other group is open.
type Groups = { grouping :: Array Grouping, closed :: Set GroupId }

-- | `padding`: from an outline to what is in it. `header`: the strip for
-- | the group's name.
type OutlineMetrics = { padding :: Number, header :: Number }

defaultOutline :: OutlineMetrics
defaultOutline = { padding: 8.0, header: 18.0 }

-- | What a caller fixes of a node: how big its box is, and where its ports
-- | are (each on a side of that box, as an engine would place it). A port
-- | not listed is left to the engine; a node fixed with no ports has its
-- | size fixed and nothing else.
type FixedNode = { width :: Number, height :: Number, ports :: Array PlacedPort }

-- | What every engine is told beside the projection. `words`: what is
-- | written in each node, for the engine to wrap to the breadth it gives
-- | the node and make room for; `Nothing` leaves every node as tall as the
-- | engine makes it and its label to the tree, on one line. `groups`: the
-- | open groups to outline; `Nothing` for none. `fixed`: the nodes whose
-- | size and ports the caller fixes, for an engine that promises to keep
-- | them (`KeepsFixed`); `const Nothing` fixes none.
type Picture =
  { words :: Maybe (Node -> Words)
  , lettering :: Lettering
  , groups :: Maybe Groups
  , outline :: OutlineMetrics
  , fixed :: Node -> Maybe FixedNode
  }

-- | No words set, no group outlined, no node fixed.
plainPicture :: Picture
plainPicture = { words: Nothing, lettering: defaultLettering, groups: Nothing, outline: defaultOutline, fixed: const Nothing }

-- | The open groups a drawn element is in, outermost first, and every
-- | group's name. A step is where `Member` puts it and an item where
-- | `Holds` does; a closed group's step and its summary are in the groups
-- | their group is in; an item a closed group holds that is drawn all the
-- | same (an open step writes it) is in the open groups over that group.
-- | An element no group holds is in none.
openPaths :: Groups -> { pathOf :: ElementKey -> Array GroupId, nameOf :: GroupId -> String }
openPaths groups =
  { pathOf: case _ of
      StepKey step -> fromMaybe [] (Map.lookup step found.steps)
      ItemKey item -> fromMaybe [] (Map.lookup item found.items)
      WireKey _ -> []
  , nameOf: \group@(GroupId written) -> fromMaybe written (Map.lookup group found.names)
  }
  where
  nothing = { steps: Map.empty, items: Map.empty, names: Map.empty }
  found = foldl (walk [] false) nothing groups.grouping

  -- what a grouping says outright (`Member`, `Holds`) stands over what is
  -- said of a group's own step and summary
  walk path shut known = case _ of
    Member step -> known { steps = Map.insert step path known.steps }
    Holds item -> known { items = Map.insert item path known.items }
    Group group name inner ->
      let
        isShut = shut || Set.member group groups.closed
        own = known
          { steps = Map.alter (keep path) (GroupStep group) known.steps
          , items = Map.alter (keep path) (GroupItem group) known.items
          , names = Map.insert group name known.names
          }
      in
        foldl (walk (if isShut then path else Array.snoc path group) isShut) own inner

  keep path = case _ of
    Just said -> Just said
    Nothing -> Just path

-- | What the law of conserved widths needs and no layout holds: the pixels
-- | to one unit of width, and an edge's width in units.
type Conservation wire = { pixelsPerUnit :: Number, unitsOf :: Edge wire -> Number }

-- | What the law of scaled widths needs: the pixels to one unit of width,
-- | the least breadth a ribbon is drawn at (so that one unit still shows),
-- | and an edge's width in units.
type Scaling wire = { pixelsPerUnit :: Number, least :: Number, unitsOf :: Edge wire -> Number }

-- | How broad a ribbon of so many units is at a scaling: its units at the
-- | scale, and never less than the least. Units that are not a positive
-- | number are none, and drawn at the least.
scaledBreadth :: forall wire. Scaling wire -> Number -> Number
scaledBreadth scaling units = max scaling.least (scaling.pixelsPerUnit * (if isFinite units && units > 0.0 then units else 0.0))

-- | What the laws of a ranked layout (`Hylograph.Flow.Render.Ranked`, 0.8)
-- | need and no layout holds: how tall a row is and where the first one
-- | begins, so that a node's row can be read from its box
-- | (`rowOfBox`), and the key the rows were told to be ordered by, if any.
type Ranking = { rowHeight :: Number, top :: Number, key :: Maybe (ElementKey -> Number) }

-- | The row a box stands in under a ranking: the row its middle is in.
rowOfBox :: Ranking -> Box -> Int
rowOfBox ranking box = Int.floor ((box.y + box.height / 2.0 - ranking.top) / ranking.rowHeight)

-- | A law that holds of some engines' layouts and not of every layout; an
-- | engine lists the ones it keeps. What each says exactly is in
-- | `Hylograph.Flow.Render.Laws`.
-- |
-- | - `FlowsForward`: an edge not turned back runs with the flow, and where
-- |   the projection has no cycle no edge is turned back.
-- | - `LayersAligned`: the nodes of one layer stand in one line across the
-- |   flow.
-- | - `RoutesOrthogonal`: every route is straight legs along the axes.
-- | - `WidthsConserved`: every route is a ribbon as broad as its quantity
-- |   says, and at each node the ribbons of a side stand in the node, beside
-- |   one another, and the node is as tall as the broader side.
-- | - `KeepsFixed` (0.4): every node the picture fixes has the size it was
-- |   given and exactly the ports it was given, where it was given them.
-- | - `WidthsScaled` (0.4): every route is a ribbon as broad as its units
-- |   at the scale, or the least breadth where that is more. Nothing is
-- |   said of the node: an engine that keeps the caller's sizes cannot also
-- |   make a node as tall as what passes through it (a table of 240 rows
-- |   gives one value: 240 units in, one out).
-- | - `WidthsCarried` (0.6): as `WidthsConserved`, but a node is *at least*
-- |   as broad as its broader side, not exactly: the unfolding engine's
-- |   closed group is as broad as the most of its inside that is ever
-- |   abreast, which can be more than crosses its boundary.
-- | - `StaysWithin` (0.7): the ink of every route is inside the picture,
-- |   a ribbon turned back and broad among them.
-- | - `RanksInOrder` (0.8): one element to a row (an item folded into the
-- |   step that writes it shares that step's row, and nothing else does);
-- |   every edge not turned back runs from a row to a later one (or, into
-- |   a folded item, within its writer's row); and where the ranking has a
-- |   key, the rows' keys never fall down the page.
-- | - `LanesLeast` (0.8): across every boundary between two rows, the
-- |   edges crossing it stand in exactly as many lanes (distinct places
-- |   across the page) as there are bundles alive there, a bundle being
-- |   the edges leaving one row; so the widest boundary's lanes are the
-- |   most bundles alive anywhere, which for a fixed order is the least
-- |   any drawing can use.
-- | - `LiesFlat` (0.8): no ribbon drawn as a band folds over itself. One
-- |   that goes forward runs along the flow all the way (its centre line
-- |   never turns back), so swept (`Route.sweptPath`) its two sides never
-- |   cross; one turned back turns nowhere tighter than half its breadth,
-- |   so stroked the inside of a turn never turns over.
data Promise wire
  = FlowsForward
  | LayersAligned
  | RoutesOrthogonal
  | WidthsConserved (Conservation wire)
  | KeepsFixed
  | WidthsScaled (Scaling wire)
  | WidthsCarried (Conservation wire)
  | StaysWithin
  | RanksInOrder Ranking
  | LanesLeast Ranking
  | LiesFlat

-- | A layout engine: what it is called, what it promises of every layout it
-- | makes, and the making.
newtype Engine wire = Engine
  { name :: String
  , promises :: Array (Promise wire)
  , layout :: Picture -> Projection wire -> Layout wire
  }

-- | An engine's layout of a projection.
run :: forall wire. Engine wire -> Picture -> Projection wire -> Layout wire
run (Engine engine) = engine.layout

engineName :: forall wire. Engine wire -> String
engineName (Engine engine) = engine.name

promises :: forall wire. Engine wire -> Array (Promise wire)
promises (Engine engine) = engine.promises
