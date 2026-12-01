-- | The ranked drawing as a HATS tree (0.8), read in node: the lanes and
-- | dots by the one tree every engine's layout is drawn by, the table in
-- | the same SVG, under the edges; each row of the table where the table
-- | says, with its element's key, its mark and its bar; every frame of a
-- | morph drawn whole; and `Fitted` labels, which keep words where they
-- | fit and drop them where they do not.
module Test.Render.RankedTree (suite) where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (all, for_)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Number (abs)
import Data.Number as Number
import Data.Set as Set
import Effect (Effect)
import Effect.Console (log)
import Effect.Ref as Ref
import Hylograph.Flow (Drawing(..), project)
import Hylograph.Flow.Grouping (collapse)
import Hylograph.Flow.Render.Engine (Direction(..), Layout, plainPicture, run)
import Hylograph.Flow.Render.Morph (Way(..), frameAt, morph)
import Hylograph.Flow.Render.Ranked (Items(..), defaultOptions, defaultSpacing, plan, ranked)
import Hylograph.Flow.Render.Ranked.Table (Cell(..), Mark(..), Table, TableRow, barOf, markName, table)
import Hylograph.Flow.Render.Ranked.Tree (rankedTree)
import Hylograph.Flow.Render.Sankey (Widths(..), defaultMetrics, sankeyToward)
import Hylograph.Flow.Render.Tree (Gesture(..), Labels(..), Pointed(..), groupName, keyName, plainDecoration, plainDress, treeWith)
import Hylograph.HATS (Tree)
import Test.Render.Fixtures (expect)
import Test.Render.Generated (made)
import Test.Render.Realized (Realized, attribute, children, clicks, everything, hasClass, realize)

-- | The root of a realized tree, where it is one element.
rootOf :: Tree -> Maybe Realized
rootOf drawn = case realize drawn of
  Right [ root ] -> Just root
  _ -> Nothing

-- | The children of the root, by their classes.
layers :: Realized -> Array String
layers root = children root <#> \child -> fromMaybe "" (attribute "class" child)

-- | The table's rows as drawn.
rowsDrawn :: Realized -> Array Realized
rowsDrawn root = Array.filter (\r -> hasClass "flow-table-row" r || hasClass "flow-table-heading" r) (everything root)

columnsOf :: Array { name :: String, width :: Number, cell :: Array Int -> Cell }
columnsOf =
  [ { name: "name", width: 100.0, cell: \nodes -> Words ("node " <> show nodes) }
  , { name: "mark", width: 60.0, cell: \nodes -> if Array.head nodes == Just 0 then Blank else Marked (if fromMaybe 0 (Array.head nodes) `mod` 2 == 0 then Ok else Failed) }
  , { name: "time", width: 100.0, cell: \nodes -> let at = Int.toNumber (fromMaybe 0 (Array.head nodes)) in Timed { start: at, end: if at > 5.0 then Nothing else Just (at + 2.0) } }
  ]

suite :: Effect Unit
suite = do
  log "render: the ranked drawing as a HATS tree"
  for_ (Array.range 1 20) \seed -> do
    let
      m = made seed
      cut = Set.empty
      p = project Both (collapse m.grouping cut m.flow)
      given = plainPicture { groups = Just { grouping: m.grouping, closed: cut } }
      options = defaultOptions { items = ItemsFolded }
      laid = run (ranked options) given p
      found = table defaultSpacing (plan options given p) columnsOf
    case rootOf (rankedTree plainDress plainDecoration { table: found, shown: 1.0 } laid) of
      Nothing -> expect ("seed " <> show seed <> ": the ranked tree is one SVG") false
      Just root -> do
        let drawn = rowsDrawn root
        expect ("seed " <> show seed <> ": the table is drawn over the outlines and under the edges, in the one SVG")
          (layers root == [ "flow-outlines", "flow-ties", "flow-beneath", "flow-edges", "flow-nodes", "flow-flags" ])
        expect ("seed " <> show seed <> ": a drawn row for each of the table's " <> show (Array.length found.rows) <> " rows, in order, each at its row")
          (Array.length drawn == Array.length found.rows && all identity (Array.zipWith (\r d -> attribute "data-row" d == Just (show r.row)) found.rows drawn))
        expect ("seed " <> show seed <> ": each heading row is its group's, and each other row carries its element's key")
          (Array.zipWith (rowAgrees laid) found.rows drawn # all identity)
        expect ("seed " <> show seed <> ": each row's mark and bar are its first mark's and its first bar's, the bar where the table puts it")
          (Array.zipWith (cellsAgree found) found.rows drawn # all identity)
        expect ("seed " <> show seed <> ": no dot is labelled, and no outline writes its name (the table's heading does)")
          ( Array.filter (hasClass "flow-node") (everything root) # all \n -> hasClass "flow-unlabelled" n && Array.null (Array.filter (hasClass "flow-label") (everything n)))
        expect ("seed " <> show seed <> ": every outline is drawn, with no label of its own")
          (Array.length (Array.filter (hasClass "flow-outline") (everything root)) == Array.length laid.outlines && Array.null (Array.filter (hasClass "flow-outline-label") (everything root)))

  log "render: every tree has the same layers, so one drawn over another in one container finds each where it was"
  for_ (Array.range 1 10) \seed -> do
    let
      m = made seed
      p = project Both m.flow
      given = plainPicture { groups = Just { grouping: m.grouping, closed: Set.empty } }
      layered = run (sankeyToward TopDown defaultMetrics Plain) given p
      rankedLaid = run (ranked defaultOptions) given p
      found = table defaultSpacing (plan defaultOptions given p) columnsOf
      layersOf drawn = maybe [] layers (rootOf drawn)
    expect ("seed " <> show seed <> ": the layered tree's layers are the ranked tree's, table and all")
      (layersOf (treeWith plainDress plainDecoration layered) == layersOf (rankedTree plainDress plainDecoration { table: found, shown: 1.0 } rankedLaid) && layersOf (treeWith plainDress plainDecoration layered) == [ "flow-outlines", "flow-ties", "flow-beneath", "flow-edges", "flow-nodes", "flow-flags" ])

  log "render: a row tells its gestures"
  do
    let
      m = made 3
      p = project Both m.flow
      given = plainPicture { groups = Just { grouping: m.grouping, closed: Set.empty } }
      laid = run (ranked defaultOptions) given p
      found = table defaultSpacing (plan defaultOptions given p) columnsOf
    told <- Ref.new ([] :: Array Pointed)
    let decoration = plainDecoration { notify = \gesture pointed -> when (gesture == Clicked) (Ref.modify_ (_ <> [ pointed ]) told) }
    case rootOf (rankedTree plainDress decoration { table: found, shown: 1.0 } laid) of
      Nothing -> expect "the ranked tree is one SVG" false
      Just root -> do
        let drawn = rowsDrawn root
        for_ drawn \row -> for_ (clicks row) identity
        said <- Ref.read told
        let
          wanted = found.rows # Array.mapMaybe \r -> case r.heading of
            Just heading -> Just (PointedGroup heading.group)
            Nothing -> Array.head r.nodes >>= \index -> Array.find (\n -> n.index == index) laid.nodes <#> \n -> PointedElement n.node.key
        expect ("a click on each of " <> show (Array.length drawn) <> " rows tells its group or its element, once") (said == wanted && Array.length said == Array.length drawn)

  log "render: every frame of the morph is drawn whole, through the one tree"
  for_ (Array.range 1 10) \seed -> do
    let
      m = made seed
      p = project Both m.flow
      given = plainPicture { groups = Just { grouping: m.grouping, closed: Set.empty } }
      layered = run (sankeyToward TopDown defaultMetrics Plain) given p
      options = defaultOptions { items = ItemsFolded }
      rankedLaid = run (ranked options) given p
      found = table defaultSpacing (plan options given p) columnsOf
      samples = Array.range 0 20 <#> \i -> Int.toNumber i / 20.0
      whole t way = let frame = frameAt (morph way layered rankedLaid) t in case rootOf (rankedTree plainDress plainDecoration { table: found, shown: frame.table } frame.layout) of
        Just root ->
          Array.length (Array.filter (hasClass "flow-node") (everything root)) == Array.length frame.layout.nodes
            && Array.length (Array.filter (hasClass "flow-edge") (everything root)) == Array.length frame.layout.edges
            && Array.any (\g -> hasClass "flow-table" g && attribute "opacity" g == Just (show frame.table)) (everything root)
        Nothing -> false
    expect ("seed " <> show seed <> ": every node and edge drawn once, and the table at the frame's opacity, in 21 frames each way")
      (all (\t -> whole t ToRanked && whole t ToLayered) samples)

  log "render: Fitted labels"
  for_ (Array.range 1 10) \seed -> do
    let
      m = made seed
      p = project Both m.flow
      wordy = plainPicture { words = Just (\node -> { title: node.label, detail: Nothing }) }
      layered = run (sankeyToward TopDown defaultMetrics Plain) wordy p
      textsOf labels laid = case rootOf (treeWith plainDress { labels = labels } plainDecoration laid) of
        Just root -> Array.filter (\e -> hasClass "flow-label" e || hasClass "flow-label-more" e) (everything root) <#> attribute "textContent"
        Nothing -> []
      shrunk = layered { nodes = layered.nodes <#> \n -> n { box = n.box { width = 8.0, height = 8.0 } } }
    expect ("seed " <> show seed <> ": a box with room for its words keeps them, as Within; a dot has none")
      (textsOf Fitted layered == textsOf Within layered && not (Array.null (textsOf Fitted layered)) && Array.null (textsOf Fitted shrunk))

-- | A drawn row is its table row's: a heading its group's, another row its
-- | element's key.
rowAgrees :: forall wire. Layout wire -> TableRow -> Realized -> Boolean
rowAgrees laid r drawn = case r.heading of
  Just heading -> hasClass "flow-table-heading" drawn && attribute "data-group" drawn == Just (groupName heading.group) && Array.any (\e -> attribute "textContent" e == Just heading.name) (everything drawn)
  Nothing -> hasClass "flow-table-row" drawn && attribute "data-key" drawn == (Array.head r.nodes >>= \index -> Array.find (\n -> n.index == index) laid.nodes <#> \n -> keyName n.node.key)

-- | A drawn row's mark and bar are the table's.
cellsAgree :: Table -> TableRow -> Realized -> Boolean
cellsAgree found r drawn = case r.heading of
  Just _ -> true
  Nothing ->
    let
      marks = Array.mapMaybe (case _ of
        Marked m -> Just m
        _ -> Nothing) r.cells
      bars = Array.mapMaybe (case _ of
        Timed bar -> Just bar
        _ -> Nothing) r.cells
      barDrawn = Array.find (hasClass "flow-bar") (everything drawn)
      column = Array.index found.columns 2
    in
      attribute "data-mark" drawn == map markName (Array.head marks)
        && case Array.head bars, barDrawn, column of
          Just bar, Just rect, Just placed ->
            attribute "data-start" drawn == Just (show bar.start)
              && attribute "data-end" drawn == Just (maybe' bar.end)
              && near (attribute "x" rect) (placed.x + (barOf found placed bar).from)
              && hasClass "flow-bar-open" rect == (bar.end == Nothing)
          Nothing, Nothing, _ -> true
          _, _, _ -> false
  where
  maybe' = case _ of
    Just end -> show end
    Nothing -> ""
  near said wanted = case said of
    Just text -> abs (fromMaybe 0.0 (Number.fromString text) - wanted) < 1.0e-6
    Nothing -> false
