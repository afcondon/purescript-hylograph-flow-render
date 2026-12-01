-- | The ranked engine (0.8) held to its laws: on the made flows, on
-- | generated flows of up to twelve elements against a brute-force count
-- | of lanes, with keys, with groups, and through its morphs.
module Test.Render.Ranked (suite, bruteLanes, smallFlow) where

import Prelude

import Data.Array as Array
import Data.Foldable (all, foldl, for_, maximum)
import Data.Int as Int
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.Number (abs)
import Data.Set as Set
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Console (log)
import Hylograph.Flow (Drawing(..), ElementKey(..), Flow, Projection, StepId(..), project)
import Hylograph.Flow.Grouping (collapse)
import Data.String as String
import Hylograph.Flow.Render.Engine (Layout, Picture, plainPicture, run)
import Hylograph.Flow.Render.Laws (Law(..), broken, check, lanesAcross)
import Hylograph.Flow.Render.Measures (legibleLabel, spaceOf)
import Hylograph.Flow.Render.Morph (Way(..), frameAt, intact, morph, opening, resampled, settled)
import Hylograph.Flow.Render.Ranked (Items(..), Order(..), defaultOptions, defaultSpacing, mostAlive, plan, ranked, rankingOf, rowWidths)
import Hylograph.Flow.Render.Ranked.Table (Cell(..), Mark(..), barOf, table)
import Hylograph.Flow.Render.Route (Route(..), flatten)
import Hylograph.Flow.Render.Sankey (Widths(..), defaultMetrics, sankeyToward)
import Hylograph.Flow.Render.Engine (Direction(..))
import Test.Render.Fixtures (drawings, expect, expectNone, flowOf, single, subjects)
import Test.Render.Generated (made, pairsOf, cutsOf)

-- a linear congruential generator, as Generated's
next :: Int -> Int
next s = s * 1664525 + 1013904223

draw :: Int -> Int -> { value :: Int, state :: Int }
draw n s = let s' = next s in { value: (Int.quot s' 65536 `mod` 32768) `mod` max 1 n, state: s' }

-- | A flow of `count` steps (2 to 12) with edges drawn from a seed, every
-- | edge from an earlier step to a later one, the steps listed in an order
-- | made from the seed (so the list is not the topological order). Drawn
-- | by `Steps`, its projection has `count` elements.
smallFlow :: Int -> { flow :: Flow Unit Unit Number, count :: Int, times :: Array Int }
smallFlow seed =
  let
    d0 = draw 11 (seed * 7919 + 3)
    count = 2 + d0.value
    name i = "s" <> show i
    pairs = do
      i <- Array.range 0 (count - 1)
      j <- Array.range (i + 1) (count - 1)
      pure (Tuple i j)
    chosen = foldl (\acc (Tuple i j) -> let d = draw 10 acc.state in { state: d.state, links: if d.value < 3 then Array.snoc acc.links (Tuple i j) else acc.links }) { state: d0.state, links: [] } pairs
    order = map _.i $ Array.sortWith _.key $ (foldl (\acc i -> let d = draw 1000 acc.state in { state: d.state, out: Array.snoc acc.out { i, key: d.value } }) { state: chosen.state, out: [] } (Array.range 0 (count - 1))).out
    times = (foldl (\acc _ -> let d = draw 50 acc.state in { state: d.state, out: Array.snoc acc.out d.value }) { state: next chosen.state, out: [] } (Array.range 0 (count - 1))).out
    item (Tuple i j) = name i <> ">" <> name j
  in
    { count
    , times
    , flow: flowOf [] $ order <#> \i ->
        { step: name i
        , reads: Array.filter (\(Tuple _ j) -> j == i) chosen.links <#> \link -> single (item link)
        , writes: Array.filter (\(Tuple k _) -> k == i) chosen.links <#> \link -> single (item link)
        }
    }

-- | The least lanes the bundles' intervals can be coloured with, by trying
-- | every assignment: two bundles alive across one boundary take two lanes.
bruteLanes :: Array { first :: Int, last :: Int } -> Int
bruteLanes bundles = fromMaybe (Array.length bundles) (Array.find colourable (Array.range 0 (Array.length bundles)))
  where
  meets a b = a.first <= b.last && b.first <= a.last
  colourable k = go 0 []
    where
    go at given = case Array.index bundles at of
      Nothing -> true
      Just bundle -> Array.any (\colour -> not (Array.any (\(Tuple other c) -> c == colour && meets bundle other) given) && go (at + 1) (Array.snoc given (Tuple bundle colour))) (if k <= 0 then [] else Array.range 0 (k - 1))

held :: forall wire. String -> Array Law -> _ -> Picture -> _ -> Effect Unit
held name allowed engine given projection =
  let
    laid = run engine given projection
    found = Array.filter (\fault -> not (Array.elem fault.law allowed)) (check engine given projection laid)
  in
    expectNone name (map _.words found)

suite :: Effect Unit
suite = do
  log "render: the ranked engine on the made flows"
  for_ subjects \subject -> for_ drawings \d -> for_ [ ItemRows, ItemsFolded ] \items -> do
    let
      p = project d.drawing subject.flow
      options = defaultOptions { items = items }
    held (subject.name <> ", " <> d.name <> ", " <> show items <> ": every general law and every promise") [] (ranked options) plainPicture p

  log "render: a step that writes nine items, folded: its chips stay in the picture (the Victoria line's King's Cross, found by the workbench)"
  let
    fanned = flowOf [] [ { step: "kings cross", reads: [ single "from the north" ], writes: map single [ "to the south", "a", "b", "c", "d", "e", "f", "g", "h" ] }, { step: "euston", reads: [ single "to the south" ], writes: [] } ]
  held "nine items folded into one row: every law" [] (ranked defaultOptions { items = ItemsFolded }) plainPicture (project Both fanned)

  log "render: the ranked engine on 300 generated flows of 2 to 12 steps"
  for_ (Array.range 1 300) \seed -> do
    let
      small = smallFlow seed
      p = project Steps small.flow
      found = plan defaultOptions plainPicture p
      laid = run (ranked defaultOptions) plainPicture p
      brute = bruteLanes (found.bundles <#> \b -> { first: b.first, last: b.last })
      faults = check (ranked defaultOptions) plainPicture p laid
    when (not (Array.null faults)) (log ("    seed " <> show seed <> ": " <> show (map _.words faults)))
    expect ("seed " <> show seed <> ", " <> show small.count <> " steps: the laws hold, and its " <> show found.lanes <> " lanes are the brute force's " <> show brute <> " and the most alive, " <> show (mostAlive found))
      (Array.null faults && found.lanes == brute && found.lanes == mostAlive found)

  log "render: a key orders the rows"
  for_ (Array.range 1 100) \seed -> do
    let
      small = smallFlow seed
      p = project Steps small.flow
      -- a start time made monotone along the edges
      own key = case key of
        StepKey (StepId name) -> Int.toNumber (fromMaybe 0 (Int.fromString (String.drop 1 name) >>= Array.index small.times))
        _ -> 0.0
      keyOf = monotone p own
      options = defaultOptions { order = ByKey keyOf }
      laid = run (ranked options) plainPicture p
      ranking = rankingOf options
      rowsByKey = Array.sortWith (\n -> n.box.y) laid.nodes <#> \n -> keyOf n.node.key
    expectNone ("seed " <> show seed <> ": by a key, every law holds") (map _.words (check (ranked options) plainPicture p laid))
    expect ("seed " <> show seed <> ": the rows read down the page are in the key's order") (Array.sort rowsByKey == rowsByKey && isJust ranking.key)

  log "render: the ranked engine on the generated flows' cuts"
  for_ (Array.range 1 30) \seed -> do
    let m = made seed
    for_ (cutsOf m.grouping) \cut -> for_ [ ItemRows, ItemsFolded ] \items -> do
      let
        p = project Both (collapse m.grouping cut m.flow)
        given = plainPicture { groups = Just { grouping: m.grouping, closed: cut } }
        options = defaultOptions { items = items }
      held ("seed " <> show seed <> ", " <> show (Set.size cut) <> " closed, " <> show items) [] (ranked options) given p

  log "render: opening a group parts the rows, and moves nothing outside it but down (where every group is one run)"
  let
    opened = do
      seed <- Array.range 1 30
      let m = made seed
      pair <- pairsOf m.grouping
      let
        options = defaultOptions { items = ItemsFolded }
        laidOf cut = run (ranked options) (plainPicture { groups = Just { grouping: m.grouping, closed: cut } }) (project Both (collapse m.grouping cut m.flow))
        shut = laidOf pair.shut
        open = laidOf pair.open
        oneRun laid = Array.length (Array.nub (map _.group laid.outlines)) == Array.length laid.outlines
      pure { seed, group: pair.group, single: oneRun open && oneRun shut, moved: inPlace shut open }
    single = Array.filter _.single opened
    tied = Array.filter (not <<< _.single) opened
  for_ single \found -> expect ("seed " <> show found.seed <> ", opening " <> show found.group <> ": " <> found.moved.said) found.moved.ok
  log ("    " <> show (Array.length single) <> " pairs with every group one run, all in place; " <> show (Array.length tied) <> " with a group in tied runs (its members cannot be rows together), of which " <> show (Array.length (Array.filter _.moved.ok tied)) <> " in place all the same")

  log "render: the morph, both ways"
  for_ (Array.range 1 20) \seed -> do
    let
      m = made seed
      p = project Both m.flow
      given = plainPicture { groups = Just { grouping: m.grouping, closed: Set.empty } }
      layered = run (sankeyToward TopDown defaultMetrics Plain) given p
      rankedLaid = run (ranked defaultOptions { items = ItemsFolded }) given p
      forward = morph ToRanked layered rankedLaid
      backward = morph ToLayered layered rankedLaid
      samples = Array.range 0 40 <#> \i -> Int.toNumber i / 40.0
    expect ("seed " <> show seed <> ": no node or edge is lost or doubled in any of 41 frames, either way")
      (all (\t -> intact p (frameAt forward t).layout && intact p (frameAt backward t).layout) samples)
    expect ("seed " <> show seed <> ": the first and last frames are the two layouts, both ways")
      (sameLayout (frameAt forward 0.0).layout layered && sameLayout (frameAt forward 1.0).layout rankedLaid
        && sameLayout (frameAt backward 0.0).layout rankedLaid && sameLayout (frameAt backward 1.0).layout layered)
    expect ("seed " <> show seed <> ": the table is faded out until the last stage, and in at the end")
      ((frameAt forward 0.5).table == 0.0 && (frameAt forward 1.0).table == 1.0 && (frameAt backward 0.0).table == 1.0)
  expect "reduced motion goes straight to the end" (settled true 0.0 == 1.0 && settled false 0.25 == 0.25)
  expect "a resampled route keeps its ends and has the points asked for"
    ( case resampled 16 (Polyline { from: { x: 0.0, y: 0.0 }, through: [ { x: 0.0, y: 10.0 } ], to: { x: 30.0, y: 10.0 }, jumps: [] }) of
        route@(Polyline line) -> Array.length (flatten route) == 16 && line.from == { x: 0.0, y: 0.0 } && line.to == { x: 30.0, y: 10.0 } && abs ((fromMaybe { x: 0.0, y: 0.0 } (Array.index line.through 0)).y - 40.0 / 15.0) < 1.0e-9
        _ -> false
    )

  log "render: the table beside the lanes"
  let
    tp = project Steps (smallFlow 7).flow
    tplan = plan defaultOptions plainPicture tp
    columns =
      [ { name: "name", width: 100.0, cell: \nodes -> Words (show nodes) }
      , { name: "mark", width: 60.0, cell: \_ -> Marked Ok }
      , { name: "time", width: 100.0, cell: \nodes -> Timed { start: Int.toNumber (fromMaybe 0 (Array.head nodes)), end: Just (Int.toNumber (fromMaybe 0 (Array.head nodes)) + 1.0) } }
      ]
    found = table defaultSpacing tplan columns
  expect "the table has a row for each row of the lanes, at the lanes' height"
    (Array.length found.rows == Array.length tplan.entries && all (\row -> row.height == defaultSpacing.row) found.rows)
  expect "its bars are on one scale: the earliest at the left, the latest at the right"
    ( case Array.index found.columns 2, found.span of
        Just column, Just span -> (barOf found column { start: span.start, end: Just span.start }).from == 2.0 && abs ((barOf found column { start: span.start, end: Just span.end }).to - (column.width - 2.0)) < 1.0e-9
        _, _ -> false
    )

  log "render: the space a drawing takes"
  let
    square = { direction: TopDown, nodes: [], edges: [], outlines: [], width: 640.0, height: 1600.0 } :: Layout Unit
    space = spaceOf { width: 320.0, label: 12.0, stroke: 1.0, ink: 0.0 } square
  expect "fitted to half its breadth, it is drawn at a half, its labels 6 px (illegible), 800 px tall, one screen"
    (space.scale == 0.5 && space.label == 6.0 && not space.legible && space.height == 800.0 && space.screens == 1.0 && legibleLabel == 11.0)
  expect "a drawing is never enlarged to fit" ((spaceOf { width: 1280.0, label: 12.0, stroke: 1.0, ink: 0.0 } square).scale == 1.0)
  expect "the rows' widths are never less than the lanes alive" (rowWidths tplan # all (_ >= 0))

-- | Two layouts the same: boxes, routes, outlines, size.
sameLayout :: forall wire. Layout wire -> Layout wire -> Boolean
sameLayout a b =
  map _.box a.nodes == map _.box b.nodes && map _.route a.edges == map _.route b.edges && map _.box a.outlines == map _.box b.outlines && a.width == b.width && a.height == b.height

-- | Of a closed and an open ranked layout: every node in both is in the
-- | same row or a later one, and the ones before the opened group's row
-- | did not move.
inPlace :: forall wire. Layout wire -> Layout wire -> { ok :: Boolean, said :: String }
inPlace shut open =
  let
    yOf laid = Map.fromFoldable (laid.nodes <#> \n -> Tuple n.node.key n.box.y)
    before = yOf shut
    after = yOf open
    common = Array.mapMaybe (\(Tuple key y) -> Map.lookup key after <#> \y' -> { key, y, y' }) (Map.toUnfoldable before)
    up = Array.filter (\c -> c.y' < c.y - 1.0e-9) common
  in
    { ok: Array.null up, said: if Array.null up then "no row moved up" else show (Array.length up) <> " rows moved up, first " <> show (map _.key (Array.head up)) }

monotone :: forall wire. Projection wire -> (ElementKey -> Number) -> ElementKey -> Number
monotone p own = \key -> fromMaybe 0.0 (Map.lookup key keys)
  where
  feeders = Map.fromFoldableWith (<>) (p.edges <#> \e -> Tuple e.to [ e.from ])
  -- relaxed once for each node: enough for any path in a flow with no cycle
  start = Map.fromFoldable (p.nodes <#> \n -> Tuple n.key (own n.key))
  relax m = foldl (\acc n -> Map.insert n.key (max (own n.key) (fromMaybe 0.0 (maximum (Array.mapMaybe (\from -> Map.lookup from acc) (fromMaybe [] (Map.lookup n.key feeders)))))) acc) m p.nodes
  keys = foldl (\m _ -> relax m) start p.nodes
