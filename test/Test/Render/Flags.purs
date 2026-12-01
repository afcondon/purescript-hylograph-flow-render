-- | Flags and fitting (0.8), read in node.
-- |
-- | `Dress.flagged`: an element flagged is drawn with one mark whatever the
-- | engine: a node ringed round its box, a ribbon that carries a flagged
-- | item (or is a flagged wire) with a diamond at the middle of its line;
-- | nothing else is flagged, and the layer is there, empty, when nothing
-- | is. `fitted`: a tree scaled to a width, never enlarged, its view the
-- | tree's whole picture.
module Test.Render.Flags (suite) where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (all, for_)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Number as Number
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..), Replacement(..))
import Effect (Effect)
import Effect.Console (log)
import Hylograph.Flow (Drawing(..), ElementKey(..), Projection, StepId(..), project)
import Hylograph.Flow.Render.Morph (intact)
import Hylograph.Flow.Grouping (collapse)
import Hylograph.Flow.Render.Engine (Direction(..), Engine, plainPicture, run)
import Hylograph.Flow.Render.Ranked (defaultOptions, ranked)
import Hylograph.Flow.Render.Route (Point, flatten)
import Hylograph.Flow.Render.Sankey (Widths(..), defaultMetrics, sankey, sankeyToward)
import Hylograph.Flow.Render.Tree (fitted, leastScale, keyName, plainDecoration, plainDress, treeWith)
import Hylograph.HATS (Tree)
import Test.Render.Fixtures (expect)
import Test.Render.Generated (made, quantity)
import Test.Render.Realized (Realized, attribute, children, hasClass, realize)

rootOf :: Tree -> Maybe Realized
rootOf drawn = case realize drawn of
  Right [ root ] -> Just root
  _ -> Nothing

flagsOf :: Realized -> Array Realized
flagsOf root = case Array.find (hasClass "flow-flags") (children root) of
  Just layer -> children layer
  Nothing -> []

-- | The numbers of a path's `d`, in pairs.
pointsOf :: String -> Array { x :: Number, y :: Number }
pointsOf d = pairs (Array.mapMaybe Number.fromString (String.split (Pattern ",") (spaced d) >>= String.split (Pattern " ")))
  where
  spaced = String.replaceAll (Pattern "M") (Replacement " ") <<< String.replaceAll (Pattern "L") (Replacement " ") <<< String.replaceAll (Pattern "Q") (Replacement " ") <<< String.replaceAll (Pattern "Z") (Replacement " ")
  pairs xs = case Array.uncons xs of
    Just { head: x, tail } -> case Array.uncons tail of
      Just { head: y, tail: rest } -> [ { x, y } ] <> pairs rest
      Nothing -> []
    Nothing -> []

suite :: Effect Unit
suite = do
  log "render: an element flagged has one mark, in every engine"
  for_ (Array.range 1 20) \seed -> do
    let
      m = made seed
      p = project Steps (collapse m.grouping Set.empty m.flow)
      engines :: Array { name :: String, engine :: Engine (Array Number) }
      engines =
        [ { name: "layered", engine: sankeyToward TopDown defaultMetrics Plain }
        , { name: "Sankey", engine: sankey defaultMetrics quantity }
        , { name: "ranked", engine: ranked defaultOptions }
        ]
      -- every other node, and the item every third edge carries
      nodeKeys = Array.mapMaybe (\i -> _.key <$> Array.index p.nodes i) (Array.filter (\i -> i `mod` 2 == 0) (Array.range 0 (Array.length p.nodes - 1)))
      edgeItems = Array.mapMaybe (\i -> Array.index p.edges i >>= \e -> Array.head e.via) (Array.filter (\i -> i `mod` 3 == 0) (Array.range 0 (Array.length p.edges - 1)))
      flagged = nodeKeys <> edgeItems
    for_ engines \found -> do
      let
        laid = run found.engine plainPicture p
        drawn = rootOf (treeWith plainDress { flagged = flagged } plainDecoration laid)
        plain = rootOf (treeWith plainDress plainDecoration laid)
        flags = maybe' [] flagsOf drawn
        ringed = Array.filter (\n -> Array.elem n.node.key flagged) laid.nodes
        diamonded = Array.filter (\e -> Array.any (\k -> Array.elem k flagged) e.edge.via) laid.edges
      expect ("seed " <> show seed <> ", " <> found.name <> ": nothing flagged, the layer is there and empty")
        (map (\root -> Array.any (hasClass "flow-flags") (children root) && Array.null (flagsOf root)) plain == Just true)
      expect ("seed " <> show seed <> ", " <> found.name <> ": one flag for each node flagged and each ribbon carrying a flagged item (" <> show (Array.length ringed) <> " and " <> show (Array.length diamonded) <> ")")
        (Array.length flags == Array.length ringed + Array.length diamonded)
      expect ("seed " <> show seed <> ", " <> found.name <> ": each node's flag rings its box, 4 px out, and names it")
        ( all identity $ ringed <#> \n -> case Array.find (\f -> attribute "data-key" f == Just (keyName n.node.key)) flags of
            Just f ->
              let
                points = pointsOf (fromMaybe "" (attribute "d" f))
                xs = map _.x points
                ys = map _.y points
              in
                hasClass "flow-flag" f
                  && near (Array.foldl min 1.0e9 xs) (n.box.x - 4.0)
                  && near (Array.foldl max (-1.0e9) xs) (n.box.x + n.box.width + 4.0)
                  && near (Array.foldl min 1.0e9 ys) (n.box.y - 4.0)
                  && near (Array.foldl max (-1.0e9) ys) (n.box.y + n.box.height + 4.0)
            Nothing -> false
        )
      expect ("seed " <> show seed <> ", " <> found.name <> ": each ribbon's flag names the item it carries and stands on the ribbon's line")
        ( all identity $ diamonded <#> \e -> Array.any
            ( \f ->
                Array.any (\k -> attribute "data-key" f == Just (keyName k)) e.edge.via
                  && case pointsOf (fromMaybe "" (attribute "d" f)) of
                    [ top, _, _, _ ] -> onLine { x: top.x, y: top.y + 6.0 } (flatten e.route)
                    _ -> false
            )
            flags
        )
      expect ("seed " <> show seed <> ", " <> found.name <> ": a flag takes no pointer")
        (all (\f -> attribute "pointer-events" f == Just "none") flags)

  log "render: a step flagged is the same mark in every engine"
  do
    let
      m = made 7
      p = project Steps m.flow
      keys = Array.take 1 (Array.mapMaybe (\n -> case n.key of
        StepKey _ -> Just n.key
        _ -> Nothing) p.nodes)
      kinds = [ sankeyToward TopDown defaultMetrics Plain, sankey defaultMetrics quantity, ranked defaultOptions ] <#> \engine ->
        maybe' [] (\root -> flagsOf root <#> \f -> { cls: attribute "class" f, key: attribute "data-key" f, stroke: attribute "stroke" f, width: attribute "stroke-width" f })
          (rootOf (treeWith plainDress { flagged = keys } plainDecoration (run engine plainPicture p)))
    expect "the one flag is drawn alike by the layered, the Sankey and the ranked engine (class, key, ink, weight)"
      (Array.length keys == 1 && Array.length (Array.nub kinds) == 1 && map Array.length kinds == [ 1, 1, 1 ])

  log "render: intact holds of a layout with no edges, and of one with no nodes"
  do
    let
      lone = { nodes: [ { key: StepKey (StepId "a"), label: "a", inputs: [], outputs: [] } ], edges: [] }
      nothing = { nodes: [], edges: [] } :: Projection (Array Number)
    expect "a projection of one node and no edges, laid out, is intact"
      (intact lone (run (sankey defaultMetrics quantity) plainPicture lone))
    expect "an empty projection, laid out, is intact"
      (intact nothing (run (sankey defaultMetrics quantity) plainPicture nothing))
    expect "a layout that lost its one node is not"
      (not (intact lone (run (sankey defaultMetrics quantity) plainPicture nothing)))

  log "render: fitted scales a tree to a width and never enlarges it"
  for_ (Array.range 1 10) \seed -> do
    let
      m = made seed
      laid = run (sankey defaultMetrics quantity) plainPicture (project Steps m.flow)
      inner = treeWith plainDress plainDecoration laid
      at w = rootOf (fitted w laid inner)
      wide = laid.width + 4.0
      check w = case at w of
        Just root ->
          let
            -- 0.8: never below the legible scale (`leastScale`)
            scale = max leastScale (min 1.0 (w / wide))
          in
            hasClass "fitted" root
              && attribute "viewBox" root == Just ("0.0 0.0 " <> show wide <> " " <> show (laid.height + 4.0))
              && map (near (wide * scale)) (attribute "width" root >>= Number.fromString) == Just true
              && map (near ((laid.height + 4.0) * scale)) (attribute "height" root >>= Number.fromString) == Just true
              && Array.length (children root) == 1
        Nothing -> false
    expect ("seed " <> show seed <> ": at half its width it is drawn at the legible least (" <> show leastScale <> "); at twice its width, at its own size; the tree inside unchanged")
      (check (wide / 2.0) && check (wide * 2.0) && check wide)
  where
  -- within a pixel of one of the line's legs
  onLine :: Point -> Array Point -> Boolean
  onLine c line = Array.any identity (Array.zipWith (\a b -> toLeg c a b < 1.0) line (Array.drop 1 line))
  toLeg c a b =
    let
      dx = b.x - a.x
      dy = b.y - a.y
      long = dx * dx + dy * dy
      t = if long == 0.0 then 0.0 else max 0.0 (min 1.0 (((c.x - a.x) * dx + (c.y - a.y) * dy) / long))
      px = a.x + t * dx - c.x
      py = a.y + t * dy - c.y
    in
      Number.sqrt (px * px + py * py)
  near a b = Number.abs (a - b) < 0.01
  maybe' :: forall a b. b -> (a -> b) -> Maybe a -> b
  maybe' none f = case _ of
    Just a -> f a
    Nothing -> none
