-- | The line an edge is drawn along, as data.
-- |
-- | In 0.2 a placed edge held an SVG path string. A string can be drawn and
-- | nothing else: to measure an edge an earlier layout trial had to
-- | parse the string back, and a second layout engine had to print its
-- | routes as strings only for them to be read again. Here the route is a
-- | value, the string is derived from it (`svgPath`), and so are the points
-- | it is measured along (`flatten`).
-- |
-- | THE THREE ROUTES. `Route` is closed, and has exactly the routes of the
-- | three engines this renderer is built to take. None is there for an
-- | engine nobody has.
-- |
-- | - `Ribbon`, the Sankey layout's: a centre line of straight and cubic
-- |   pieces, and a `breadth`, the room the edge takes on the side of each
-- |   node it touches (its two attachment spans are the centre line's two
-- |   ends, half the breadth either way across the flow). The Sankey
-- |   layout's ribbons are as broad at one end as at the other, so the width
-- |   profile is one number; an engine that tapers one would need a profile
-- |   here, and none of the three does. `ink` says how the ribbon is drawn:
-- |   a `Band` as broad as it is, or a `Hairline` down its middle. It is an
-- |   ADT and not a second number because a stroke beside a breadth is two
-- |   numbers that can disagree, and in a band they are one.
-- | - `Polyline`, `layered-layout`'s: straight legs from point to point,
-- |   and its line jumps (where it hops over an edge it crosses). That the
-- |   bends are right angles is not in the type: that engine's routes
-- |   through nested groups are joined at the group's boundary and may
-- |   slant by a pixel or two there, so right angles are a promise an engine
-- |   makes and a law checks (`RoutesOrthogonal`), not a constructor.
-- | - `Spline`, Graphviz dot's (Stemma): cubic Bézier pieces end to end.
-- |
-- | NO ROUTE WITHOUT A LINE. Each constructor has a first point and at least
-- | one more (a `NonEmptyArray` of pieces, or a `to`), so an edge that is
-- | placed has somewhere to be drawn; an engine that cannot route an edge
-- | leaves the edge out, and the law that every edge is placed says so. The
-- | trial's `unrouted` measure counted polylines of fewer than two points;
-- | there is no such value now.
-- |
-- | MEASURING. `flatten` is the one rule by which every route becomes
-- | straight pieces: a straight piece is its two ends, a cubic piece is
-- | `curveSteps` (12) straight pieces, and a cubic whose four points lie on
-- | one line is one. It is the trial's rule (it read the same pieces back
-- | from the path string), kept so that its figures stand. A polyline's
-- | jumps are ink, not geometry: they are drawn and not measured.
module Hylograph.Flow.Render.Route
  ( Point
  , Curve
  , Piece(..)
  , Ink(..)
  , Route(..)
  , start
  , end
  , flatten
  , flattenPieces
  , curveSteps
  , length
  , turning
  , bends
  , numbers
  , transpose
  , svgPath
  , tucked
  , sweptPath
  , hopRadius
  , distance
  , cross
  , quarterTurn
  , turnedBack
  , tightestTurn
  , runsForward
  , inkBreadth
  ) where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty (NonEmptyArray)
import Data.Array.NonEmpty as NonEmptyArray
import Data.Foldable (foldl, sum)
import Data.Int (toNumber)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Number (abs, atan2, pi, sqrt)
import Data.Number.Format (toString)
import Data.Tuple (Tuple(..))

type Point = { x :: Number, y :: Number }

-- | A cubic Bézier piece from where the line has got to: it leaves towards
-- | `leaving`, arrives from `arriving`, and ends at `to`.
type Curve = { leaving :: Point, arriving :: Point, to :: Point }

-- | One piece of a ribbon's centre line, from where the last piece ended.
data Piece
  = Straight Point
  | Curved Curve

derive instance Eq Piece

instance Show Piece where
  show = case _ of
    Straight to -> "(Straight " <> show to <> ")"
    Curved curve -> "(Curved " <> show curve <> ")"

-- | How a ribbon is drawn: as broad as it is, or as a line of this stroke
-- | down its middle. `Least` (0.7) is the one stated exception to breadth
-- | being data: a ribbon too thin to be seen (its `breadth` is still the
-- | data's, and still the room it takes on its nodes) is drawn as a line of
-- | this stroke, *broader than it is*, and is not to scale. The tree marks
-- | it so, and `Laws.notToScale` lists it.
data Ink
  = Band
  | Hairline Number
  | Least Number

derive instance Eq Ink

instance Show Ink where
  show = case _ of
    Band -> "Band"
    Hairline stroke -> "(Hairline " <> show stroke <> ")"
    Least stroke -> "(Least " <> show stroke <> ")"

data Route
  = Ribbon { from :: Point, pieces :: NonEmptyArray Piece, breadth :: Number, ink :: Ink }
  | Polyline { from :: Point, through :: Array Point, to :: Point, jumps :: Array Point }
  | Spline { from :: Point, curves :: NonEmptyArray Curve }

derive instance Eq Route

instance Show Route where
  show = case _ of
    Ribbon ribbon -> "(Ribbon " <> show ribbon <> ")"
    Polyline line -> "(Polyline " <> show line <> ")"
    Spline spline -> "(Spline " <> show spline <> ")"

-- | Where a route leaves its source.
start :: Route -> Point
start = case _ of
  Ribbon ribbon -> ribbon.from
  Polyline line -> line.from
  Spline spline -> spline.from

-- | Where a route enters its target.
end :: Route -> Point
end = case _ of
  Ribbon ribbon -> pieceEnd (NonEmptyArray.last ribbon.pieces)
  Polyline line -> line.to
  Spline spline -> (NonEmptyArray.last spline.curves).to

pieceEnd :: Piece -> Point
pieceEnd = case _ of
  Straight to -> to
  Curved curve -> curve.to

-- | Straight pieces to a cubic piece.
curveSteps :: Int
curveSteps = 12

-- | A route as the points of its straight pieces, first to last; see the
-- | module's header for the rule. A point is not given twice running.
flatten :: Route -> Array Point
flatten = case _ of
  Ribbon ribbon -> flattenPieces ribbon.from (NonEmptyArray.toArray ribbon.pieces)
  Polyline line -> foldl extend [ line.from ] (Array.snoc line.through line.to)
  Spline spline -> flattenPieces spline.from (map Curved (NonEmptyArray.toArray spline.curves))

-- | A line of pieces from a point, as points.
flattenPieces :: Point -> Array Piece -> Array Point
flattenPieces from = foldl step [ from ]
  where
  step points = case _ of
    Straight to -> extend points to
    Curved curve -> case Array.last points of
      Just last -> points <> cubic last curve
      Nothing -> [ curve.to ]

extend :: Array Point -> Point -> Array Point
extend points point = case Array.last points of
  Just last | last.x == point.x && last.y == point.y -> points
  _ -> Array.snoc points point

cubic :: Point -> Curve -> Array Point
cubic p0 curve =
  -- a curve with all four points on one line is one straight piece
  if collinear p0 curve.leaving curve.to && collinear p0 curve.arriving curve.to then [ curve.to ]
  else Array.range 1 curveSteps <#> \index ->
    let
      t = toNumber index / toNumber curveSteps
      u = 1.0 - t
    in
      { x: u * u * u * p0.x + 3.0 * u * u * t * curve.leaving.x + 3.0 * u * t * t * curve.arriving.x + t * t * t * curve.to.x
      , y: u * u * u * p0.y + 3.0 * u * u * t * curve.leaving.y + 3.0 * u * t * t * curve.arriving.y + t * t * t * curve.to.y
      }
  where
  collinear a b c = abs (cross a b c) < 1.0e-9

-- | Twice the signed area of the triangle a, b, c.
cross :: Point -> Point -> Point -> Number
cross a b c = (b.x - a.x) * (c.y - a.y) - (b.y - a.y) * (c.x - a.x)

distance :: Point -> Point -> Number
distance a b = sqrt ((b.x - a.x) * (b.x - a.x) + (b.y - a.y) * (b.y - a.y))

-- | A route's length along its straight pieces, pixels.
length :: Route -> Number
length route = let points = flatten route in sum (Array.zipWith distance points (Array.drop 1 points))

-- | How far a line of points turns, in radians: the sum over every interior
-- | point of the angle turned there.
turning :: Array Point -> Number
turning points = sum (Array.zipWith (\(Tuple a b) c -> turned a b c) (Array.zip points (Array.drop 1 points)) (Array.drop 2 points))
  where
  turned a b c =
    if distance a b < 1.0e-9 || distance b c < 1.0e-9 then 0.0
    else abs (atan2 (cross a b c) ((b.x - a.x) * (c.x - b.x) + (b.y - a.y) * (c.y - b.y)))

-- | A route's total turning in right angles: one for each corner of an
-- | orthogonal route; for a curve, by how far it swings.
bends :: Route -> Number
bends route = turning (flatten route) / (pi / 2.0)

-- | Every number a route is made of, for a law that each is finite.
numbers :: Route -> Array Number
numbers = case _ of
  Ribbon ribbon -> [ ribbon.breadth ] <> inkNumbers ribbon.ink <> pointNumbers ribbon.from <> Array.concatMap pieceNumbers (NonEmptyArray.toArray ribbon.pieces)
  Polyline line -> Array.concatMap pointNumbers ([ line.from ] <> line.through <> [ line.to ] <> line.jumps)
  Spline spline -> pointNumbers spline.from <> Array.concatMap curveNumbers (NonEmptyArray.toArray spline.curves)
  where
  pointNumbers point = [ point.x, point.y ]
  curveNumbers curve = pointNumbers curve.leaving <> pointNumbers curve.arriving <> pointNumbers curve.to
  pieceNumbers = case _ of
    Straight to -> pointNumbers to
    Curved curve -> curveNumbers curve
  inkNumbers = case _ of
    Band -> []
    Hairline stroke -> [ stroke ]
    Least stroke -> [ stroke ]

-- | A route with x for y at every point: the route of a layout stood on
-- | end (0.5).
transpose :: Route -> Route
transpose = case _ of
  Ribbon ribbon -> Ribbon ribbon { from = turned ribbon.from, pieces = map piece ribbon.pieces }
  Polyline line -> Polyline { from: turned line.from, through: map turned line.through, to: turned line.to, jumps: map turned line.jumps }
  Spline spline -> Spline { from: turned spline.from, curves: map curve spline.curves }
  where
  turned point = { x: point.y, y: point.x }
  curve c = { leaving: turned c.leaving, arriving: turned c.arriving, to: turned c.to }
  piece = case _ of
    Straight to -> Straight (turned to)
    Curved c -> Curved (curve c)

-- | The radius of the hop a polyline makes over an edge it crosses.
hopRadius :: Number
hopRadius = 3.0

-- | A route as the `d` of an SVG path: absolute `M`, `L` and `C`, and for a
-- | polyline's jumps `A`. A jump is drawn as a half circle of `hopRadius`
-- | where it lies on a leg with that much of the leg clear on either side
-- | of it (of the leg's ends and of the jump before); a jump with less room
-- | is passed straight through.
svgPath :: Route -> String
svgPath = case _ of
  Ribbon ribbon -> "M" <> at ribbon.from <> Array.fold (map piece (NonEmptyArray.toArray ribbon.pieces))
  Polyline line -> "M" <> at line.from <> Array.fold (Array.zipWith (leg line.jumps) points (Array.drop 1 points))
    where
    points = foldl extend [ line.from ] (Array.snoc line.through line.to)
  Spline spline -> "M" <> at spline.from <> Array.fold (map curved (NonEmptyArray.toArray spline.curves))
  where
  at point = toString point.x <> "," <> toString point.y
  curved curve = " C" <> at curve.leaving <> " " <> at curve.arriving <> " " <> at curve.to
  piece = case _ of
    Straight to -> " L" <> at to
    Curved curve -> curved curve
  leg jumps a b =
    let
      long = distance a b
      along = { x: (b.x - a.x) / long, y: (b.y - a.y) / long }
      -- how far along the leg each jump on it is
      found = Array.sort $ jumps # Array.mapMaybe \jump ->
        let
          reach = (jump.x - a.x) * along.x + (jump.y - a.y) * along.y
          off = abs ((jump.x - a.x) * along.y - (jump.y - a.y) * along.x)
        in
          if off < 1.0e-6 && reach >= hopRadius && reach <= long - hopRadius then Just reach else Nothing
      clear = (foldl (\state reach -> if reach - state.last >= 2.0 * hopRadius then { last: reach, kept: Array.snoc state.kept reach } else state) { last: -hopRadius, kept: [] } found).kept
      pointAt reach = { x: a.x + along.x * reach, y: a.y + along.y * reach }
      hop reach = " L" <> at (pointAt (reach - hopRadius)) <> " A" <> toString hopRadius <> "," <> toString hopRadius <> " 0 0 1 " <> at (pointAt (reach + hopRadius))
    in
      Array.fold (map hop clear) <> " L" <> at b

-- | The same route, reaching `before` further back the way it leaves and
-- | `after` further on the way it arrives: for a ribbon that is to end under
-- | the box it meets and not at its edge, so that a box with round corners
-- | leaves no notch of the ground between the two. A ribbon only; another
-- | route is given back as it was.
tucked :: Number -> Number -> Route -> Route
tucked before after = case _ of
  Ribbon ribbon ->
    let
      pieces = NonEmptyArray.toArray ribbon.pieces
      first = NonEmptyArray.head ribbon.pieces
      last = NonEmptyArray.last ribbon.pieces
      -- where the last piece starts
      lastFrom = fromMaybe ribbon.from (map pieceEnd (Array.last (Array.dropEnd 1 pieces)))
      -- one step from `a` towards `b`, or towards `otherwise` where the two coincide
      way a b otherwise =
        let
          pick = if distance a b > 1.0e-9 then b else otherwise
          long = distance a pick
        in
          if long > 1.0e-9 then { x: (pick.x - a.x) / long, y: (pick.y - a.y) / long } else { x: 0.0, y: 0.0 }
      leaves = case first of
        Straight to -> way ribbon.from to to
        Curved curve -> way ribbon.from curve.leaving curve.to
      into = case last of
        Straight to -> way lastFrom to to
        Curved curve -> if distance curve.arriving curve.to > 1.0e-9 then way curve.arriving curve.to curve.to else way lastFrom curve.to curve.to
      finish = pieceEnd last
      from = { x: ribbon.from.x - leaves.x * before, y: ribbon.from.y - leaves.y * before }
      to = { x: finish.x + into.x * after, y: finish.y + into.y * after }
      lead = if before > 0.0 then [ Straight ribbon.from ] else []
      trail = if after > 0.0 then [ Straight to ] else []
    in
      Ribbon ribbon { from = if before > 0.0 then from else ribbon.from, pieces = fromMaybe ribbon.pieces (NonEmptyArray.fromArray (lead <> pieces <> trail)) }
  other -> other

-- | A ribbon as the `d` of the area it sweeps (0.5): its span on its
-- | source, carried along its centre line to its span on its target. `across`
-- | is one pixel across the flow ({ x: 0, y: 1 } where the flow runs left
-- | to right, { x: 1, y: 0 } top-down); the outline is the centre line set
-- | half the breadth to one side, the end, and the centre line set half the
-- | breadth to the other side and run backwards, closed. So both ends are
-- | flat on their nodes' sides, and the area is exactly its breadth across
-- | the flow all the way, however much it slants, which a line stroked as
-- | broad as the ribbon is not: a stroke is broad across the line. A route
-- | that is no ribbon has no breadth to sweep, and its path is `svgPath`'s.
sweptPath :: Point -> Route -> String
sweptPath across = case _ of
  Ribbon ribbon ->
    let
      half = ribbon.breadth / 2.0
      set side point = { x: point.x + side * half * across.x, y: point.y + side * half * across.y }
      at point = toString point.x <> "," <> toString point.y
      -- each piece with where it starts
      legs = (foldl (\state piece -> { from: endOf piece, found: Array.snoc state.found { from: state.from, piece } }) { from: ribbon.from, found: [] } (NonEmptyArray.toArray ribbon.pieces)).found
      endOf = case _ of
        Straight to -> to
        Curved curve -> curve.to
      out leg = case leg.piece of
        Straight to -> " L" <> at (set (-1.0) to)
        Curved curve -> " C" <> at (set (-1.0) curve.leaving) <> " " <> at (set (-1.0) curve.arriving) <> " " <> at (set (-1.0) curve.to)
      back leg = case leg.piece of
        Straight _ -> " L" <> at (set 1.0 leg.from)
        Curved curve -> " C" <> at (set 1.0 curve.arriving) <> " " <> at (set 1.0 curve.leaving) <> " " <> at (set 1.0 leg.from)
    in
      "M" <> at (set (-1.0) ribbon.from) <> Array.fold (map out legs) <> " L" <> at (set 1.0 (end (Ribbon ribbon))) <> Array.fold (map back (Array.reverse legs)) <> " Z"
  other -> svgPath other

-- | How broad a ribbon of a breadth is drawn under an ink (0.8): a band as
-- | broad as it is, a hairline or a least ribbon as its stroke.
inkBreadth :: Ink -> Number -> Number
inkBreadth ink breadth = case ink of
  Band -> breadth
  Hairline stroke -> stroke
  Least stroke -> stroke

-- | A quarter of a circle (0.8): from `from` to `to`, its two tangents
-- | meeting at `corner`, as the one cubic piece that is nearest a circle
-- | (its controls `kappa` of the way to the corner). Its radius is the
-- | distance from either end to the corner.
quarterTurn :: Point -> Point -> Point -> Piece
quarterTurn from corner to = Curved
  { leaving: { x: from.x + kappa * (corner.x - from.x), y: from.y + kappa * (corner.y - from.y) }
  , arriving: { x: to.x + kappa * (corner.x - to.x), y: to.y + kappa * (corner.y - to.y) }
  , to
  }
  where
  kappa = 0.5522847498

-- | The centre line of a ribbon turned back to close a cycle (0.8): it
-- | leaves `from` along the flow (to the right), turns down, runs down to
-- | the channel at `under`, back along it, up, and into `to` along the
-- | flow again; each of its four turns a quarter circle of `radius`. A
-- | ribbon of a breadth no more than twice the radius therefore never
-- | turns tighter than its own half breadth, and its stroke never folds
-- | over itself (`tightestTurn`). The channel must be at least two radii
-- | below both ends for the line to go only down, back and up. Where `to`
-- | is further along the flow than `from`, the line runs on past it before
-- | it turns down.
turnedBack :: { from :: Point, to :: Point, under :: Number, radius :: Number } -> { from :: Point, pieces :: NonEmptyArray Piece }
turnedBack given =
  { from: given.from
  , pieces: NonEmptyArray.cons' (Straight { x: out - r, y: given.from.y })
      [ quarterTurn { x: out - r, y: given.from.y } { x: out, y: given.from.y } { x: out, y: given.from.y + r }
      , Straight { x: out, y: given.under - r }
      , quarterTurn { x: out, y: given.under - r } { x: out, y: given.under } { x: out - r, y: given.under }
      , Straight { x: back + r, y: given.under }
      , quarterTurn { x: back + r, y: given.under } { x: back, y: given.under } { x: back, y: given.under - r }
      , Straight { x: back, y: given.to.y + r }
      , quarterTurn { x: back, y: given.to.y + r } { x: back, y: given.to.y } given.to
      ]
  }
  where
  r = given.radius
  -- down a radius past the source, or past the target where that is
  -- further on (a ribbon set aside whose target is not behind its source),
  -- so that the channel always runs back at least two radii
  out = max (given.from.x + r) (given.to.x + r)
  back = given.to.x - r

-- | How tightly a line of points turns at its tightest (0.8): the least,
-- | over its interior points, of the radius of the circle through that
-- | point and its two neighbours, which for points taken along a circle is
-- | its radius, and for three in a line is infinite. A line that never
-- | turns turns no tighter than infinity. A stroke as broad as `b` folds
-- | over itself on the inside of a turn tighter than `b / 2`. (Measured
-- | through three points, a short piece between two turns, or a corner
-- | where two long pieces meet, is read as the circle through them; the
-- | engines' lines are smooth, so this is what they turn by.)
tightestTurn :: Array Point -> Number
tightestTurn points = foldl min infinity (Array.zipWith (\(Tuple a b) c -> radiusAt a b c) (Array.zip points (Array.drop 1 points)) (Array.drop 2 points))
  where
  infinity = 1.0 / 0.0
  radiusAt a b c =
    let
      twice = abs (cross a b c)
    in
      if twice < 1.0e-9 then infinity else distance a b * distance b c * distance a c / (2.0 * twice)

-- | Whether a line of points never goes back along the flow (0.8): its x
-- | (`across` of `{ x: 0, y: 1 }`, a flow left to right) or its y (a flow
-- | top-down) never falls, to within a millionth of a pixel. A ribbon
-- | whose centre line runs forward so, swept (`sweptPath`), has two sides
-- | that are the one line moved half its breadth either way across the
-- | flow, and they never cross.
runsForward :: Point -> Array Point -> Boolean
runsForward across points = Array.all identity (Array.zipWith (\a b -> along b >= along a - 1.0e-6) points (Array.drop 1 points))
  where
  along p = if across.y /= 0.0 then p.x else p.y
