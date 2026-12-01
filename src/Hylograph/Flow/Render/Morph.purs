-- | The morph between two layouts of one projection by different engines
-- | (0.8): a layered drawing and a ranked one, both ways; and opening or
-- | closing a group in a ranked drawing.
-- |
-- | THE STAGES, layered to ranked. Each is two layouts of one projection,
-- | blended by `Reshape.blend`, so that only one kind of motion is on the
-- | page at a time (as `Hylograph.Flow.Render.Transition` stages a change
-- | of cut):
-- |
-- | 1. **into rows**: every node goes from its layered box to its ranked
-- |    one (the members of a layer, standing abreast, fold into a
-- |    sequence), its edges carried with it, and each outline goes to its
-- |    group's first ranked outline;
-- | 2. **into lanes**: the nodes stand still and every edge goes from its
-- |    layered line, carried, to its lane. The two lines are of different
-- |    kinds (a curve, a polyline of four points), so both are first
-- |    **resampled** to polylines of `points` points evenly spaced along
-- |    their length (`resampled`), which can be blended point by point;
-- | 3. **the table**: nothing moves, and the table fades in (`Frame.table`
-- |    goes from 0 to 1).
-- |
-- | Ranked to layered is the same backwards: the table fades out, the
-- | edges leave their lanes, the rows unfold into layers. The first frame
-- | is the first layout and the last the second, exactly, not resampled.
-- |
-- | Reduced motion (`prefers-reduced-motion`, `Hylograph.Flow.Render.Motion`)
-- | is the page's to ask; `settled` is what it then shows: the last frame.
-- |
-- | OPENING A GROUP IN A RANKED DRAWING (`opening`): two stages, as the
-- | unfolding engine's (`Transition.stages`) but in rows. **Make room**: the
-- | closed drawing, every node going to its row in the open one; the rows
-- | after the group part, and the group's own row stays. **Open**: the open
-- | drawing, the group's members starting at its row and going to theirs.
-- | Closing is the two backwards.
module Hylograph.Flow.Render.Morph
  ( Way(..)
  , Morph
  , morph
  , Frame
  , frameAt
  , settled
  , points
  , resampled
  , resampledRibbon
  , intact
  , opening
  , closing
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Int (floor, toNumber)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Number (sqrt)
import Data.Tuple (Tuple(..))
import Hylograph.Flow (ElementKey(..), GroupId, ItemId(..), Projection, StepId(..))
import Hylograph.Flow.Render.Engine (Box, Layout, runAt, runsOf)
import Hylograph.Flow.Render.Reshape (blend, reshaped)
import Data.Array.NonEmpty as NonEmptyArray
import Hylograph.Flow.Render.Route (Ink(..), Piece(..), Point, Route(..), flatten)
import Hylograph.Flow.Render.Tree (hairline)
import Hylograph.Flow.Render.Transition (Stage)

-- | Which way a morph runs.
data Way = ToRanked | ToLayered

derive instance Eq Way

-- | `layered`, `ranked`: the two layouts. `stages`: the three, layered to
-- | ranked. `way`: which way it is watched.
type Morph wire = { layered :: Layout wire, ranked :: Layout wire, stages :: Array (Stage wire), way :: Way }

-- | A picture part of the way: the layout, how far the table has faded in
-- | (0 to 1), and which stage it is in.
type Frame wire = { layout :: Layout wire, table :: Number, stage :: String }

-- | How many points a line is resampled to.
points :: Int
points = 16

-- | The morph between a layered and a ranked layout of one projection, to
-- | be watched the way given.
morph :: forall wire. Way -> Layout wire -> Layout wire -> Morph wire
morph way layered ranked = { layered, ranked, way, stages: [ intoRows, intoLanes, theTable ] }
  where
  flat = resampledLayout layered
  lanes = resampledLayout ranked
  rankedBox = Map.fromFoldable (ranked.nodes <#> \n -> Tuple n.index n.box)
  firstOutline = Map.fromFoldable (Array.filter (\found -> found.run == 0) (runsOf ranked.outlines) <#> \found -> Tuple found.outline.group found.outline.box)
  folded = reshaped
    { node: \n -> fromMaybe n.box (Map.lookup n.index rankedBox)
    , outline: \outline -> fromMaybe outline.box (Map.lookup outline.group firstOutline)
    , width: ranked.width
    , height: ranked.height
    }
    flat
  intoRows = { name: "into rows", from: flat, to: folded }
  intoLanes = { name: "into lanes", from: folded, to: lanes }
  theTable = { name: "the table", from: lanes, to: lanes }

-- | The frame a part of the way through (0 to 1), each stage an equal
-- | share. The ends are the two layouts themselves.
frameAt :: forall wire. Morph wire -> Number -> Frame wire
frameAt found part =
  let
    along = case found.way of
      ToRanked -> part
      ToLayered -> 1.0 - part
  in
    if along <= 0.0 then { layout: found.layered, table: 0.0, stage: "layered" }
    else if along >= 1.0 then { layout: found.ranked, table: 1.0, stage: "ranked" }
    else
      let
        count = Array.length found.stages
        scaled = along * toNumber count
        index = min (count - 1) (floor scaled)
        within = scaled - toNumber index
      in
        case Array.index found.stages index of
          Just stage ->
            { layout: blend stage.from stage.to (smooth within)
            , table: if stage.name == "the table" then within else 0.0
            , stage: stage.name
            }
          Nothing -> { layout: found.ranked, table: 1.0, stage: "ranked" }

-- | Eased in and out within a stage.
smooth :: Number -> Number
smooth t = t * t * (3.0 - 2.0 * t)

-- | Where a watched change is to be, given whether the reader asked for
-- | less motion: there, at once, the last frame; otherwise where the
-- | clock says.
settled :: Boolean -> Number -> Number
settled reduced part = if reduced then 1.0 else part

-- | A layout with every route resampled as a ribbon (`resampledRibbon`).
resampledLayout :: forall wire. Layout wire -> Layout wire
resampledLayout laid = laid { edges = laid.edges <#> \e -> e { route = resampledRibbon points e.route } }

-- | A route as a ribbon of `count` points (0.8), as `resampled` places
-- | them, its pieces straight: a ribbon keeps its breadth and its ink; a
-- | line (a polyline, a spline) is a ribbon as broad as the tree draws a
-- | line (`Tree.hairline`), inked as one. So two layouts resampled so blend
-- | ribbon for ribbon, and a ribbon's breadth goes from what it is in the
-- | one to what it is in the other (`Reshape.blend`). Until 0.8 every
-- | route was resampled to a polyline, which is drawn as a line: in a morph
-- | between two drawings of ribbons every ribbon shrank to a line at once
-- | and grew again at the end.
resampledRibbon :: Int -> Route -> Route
resampledRibbon count route = case resampled count route of
  Polyline line ->
    let
      pieces = NonEmptyArray.fromArray (map Straight (Array.snoc line.through line.to))
      inked = case route of
        Ribbon ribbon -> { breadth: ribbon.breadth, ink: ribbon.ink }
        _ -> { breadth: hairline, ink: Hairline hairline }
    in
      case pieces of
        Just found -> Ribbon { from: line.from, pieces: found, breadth: inked.breadth, ink: inked.ink }
        Nothing -> route
  other -> other

-- | A route as a polyline of `count` points (at least two), evenly spaced
-- | along its length, its two ends where they were.
resampled :: Int -> Route -> Route
resampled count route =
  let
    line = flatten route
    first = fromMaybe { x: 0.0, y: 0.0 } (Array.head line)
    last = fromMaybe first (Array.last line)
    legs = Array.zipWith (\a b -> { a, b, length: distance a b }) line (Array.drop 1 line)
    total = foldl (\sum leg -> sum + leg.length) 0.0 legs
    n = max 2 count
    at reach = (foldl
      ( \acc leg ->
          case acc.found of
            Just _ -> acc
            Nothing ->
              if reach <= acc.gone + leg.length || leg.length == 0.0 && reach <= acc.gone then
                let t = if leg.length > 0.0 then (reach - acc.gone) / leg.length else 0.0
                in acc { found = Just { x: leg.a.x + (leg.b.x - leg.a.x) * t, y: leg.a.y + (leg.b.y - leg.a.y) * t } }
              else acc { gone = acc.gone + leg.length }
      )
      { gone: 0.0, found: Nothing }
      legs).found
    inner = Array.range 1 (n - 2) <#> \i -> fromMaybe last (at (total * toNumber i / toNumber (n - 1)))
  in
    Polyline { from: first, through: inner, to: last, jumps: [] }

distance :: Point -> Point -> Number
distance a b = sqrt ((a.x - b.x) * (a.x - b.x) + (a.y - b.y) * (a.y - b.y))

-- | Whether a frame has every node of the projection once, in order, and
-- | every edge once: nothing lost or doubled on the way.
intact :: forall wire. Projection wire -> Layout wire -> Boolean
intact projection laid =
  map _.node.key laid.nodes == map _.key projection.nodes
    && map _.index laid.nodes == upTo (Array.length projection.nodes)
    && map _.index laid.edges == upTo (Array.length projection.edges)
  where
  -- 0 to n - 1; none for n of 0 (`Array.range 0 (-1)` is [0, -1])
  upTo n = if n <= 0 then [] else Array.range 0 (n - 1)

-- ---------------------------------------------------------------------------
-- Opening a group in a ranked drawing
-- ---------------------------------------------------------------------------

-- | The stages of opening groups, from the ranked drawing with them closed
-- | to the drawing with them open (see the module's header).
opening :: forall wire. Layout wire -> Layout wire -> Array (Stage wire)
opening shut open =
  [ { name: "make room", from: shut, to: roomMade }
  , { name: "open", from: folded, to: open }
  ]
  where
  inOpen = foldl (\m n -> if Map.member n.node.key m then m else Map.insert n.node.key n.box m) Map.empty open.nodes
  inShut = foldl (\m n -> if Map.member n.node.key m then m else Map.insert n.node.key n.box m) Map.empty shut.nodes

  -- the groups opened: outlined in the open drawing, not in the shut one
  opened = Array.nub (map _.group (Array.filter (\outline -> not (Array.any (\other -> other.group == outline.group) shut.outlines)) open.outlines))

  -- a group's row while shut: its step's box, or its summary's
  barOf :: GroupId -> Maybe Box
  barOf group = case Map.lookup (StepKey (GroupStep group)) inShut of
    Just box -> Just box
    Nothing -> Map.lookup (ItemKey (GroupItem group)) inShut

  -- each node of an opened group, with the bar it comes out of: the bar of
  -- the outermost opened group it is in
  barOfNode = Map.fromFoldable $ opened >>= \group -> case barOf group of
    Nothing -> []
    Just bar -> Array.filter (\outline -> outline.group == group) open.outlines >>= \outline -> outline.members <#> \member -> Tuple member bar

  roomMade = reshaped
    { node: \n -> fromMaybe n.box (Map.lookup n.node.key inOpen)
    , outline: \outline -> fromMaybe outline.box (_.box <$> runAt outline.group 0 open.outlines)
    , width: open.width
    , height: max open.height shut.height
    }
    shut

  folded = reshaped
    { node: \n -> if Map.member n.node.key inShut then n.box else fromMaybe n.box (Map.lookup n.index barOfNode)
    , outline: \outline -> if Array.elem outline.group opened then fromMaybe outline.box (barOf outline.group) else outline.box
    , width: open.width
    , height: open.height
    }
    open

-- | Closing: opening backwards.
closing :: forall wire. Layout wire -> Layout wire -> Array (Stage wire)
closing open shut = Array.reverse (opening shut open) <#> \stage ->
  { name: if stage.name == "open" then "close" else "close up", from: stage.to, to: stage.from }
