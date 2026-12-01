-- | 0.8's second round, read in node: no band folds over itself
-- | (`LiesFlat`, and a tree that sweeps a band a stroke would fold); a
-- | morph keeps a ribbon's breadth between its two ends; the abacus engine
-- | holds every general law and its promises, at every cut, and morphs
-- | with nothing lost or doubled; a word is never broken inside.
module Test.Render.RoundTwo (suite) where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Either (Either(..))
import Data.Foldable (for_, sum)
import Data.Int (toNumber)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set as Set
import Data.Tuple (Tuple(..))
import Data.String as String
import DataViz.Layout.Abacus (UnitWorth(..))
import Effect (Effect)
import Effect.Console (log)
import Hylograph.Flow (Drawing(..), project)
import Hylograph.Flow.Grouping (collapse)
import Hylograph.Flow.Render.Abacus (abacus, defaultOptions, laidOut, worthFor)
import Hylograph.Flow.Render.Abacus.Tree (abacusDecoration, wholeUnits)
import Hylograph.Flow.Render.Engine (Course(..), Direction(..), Layout, Promise(..), plainPicture, promises, run)
import Hylograph.Flow.Render.Laws (check, promiseFaults)
import Hylograph.Flow.Render.Morph (Way(..), frameAt, intact, morph)
import Hylograph.Flow.Render.Ranked (defaultOptions, ranked) as Ranked
import Hylograph.Flow.Render.Route (Ink(..), Route(..), inkBreadth)
import Hylograph.Flow.Render.Sankey (Widths(..), bundled, defaultMetrics, sankey)
import Hylograph.Flow.Render.Text (wrapWords)
import Hylograph.Flow.Render.Tree (Bands(..), fitted, leastScale, plainDecoration, plainDress, treeWith)
import Hylograph.Flow.Render.Unfold (unfolding)
import Test.Render.Fixtures (expect, expectNone, subjects)
import Test.Render.Generated (cutsOf, made, quantity)
import Test.Render.Realized (Realized, attribute, children, hasClass, realize)

-- | How broad a route is drawn.
drawnBreadth :: Route -> Number
drawnBreadth = case _ of
  Ribbon ribbon -> inkBreadth ribbon.ink ribbon.breadth
  _ -> 1.25

-- | Every element of a realized tree, depth first.
everything :: Realized -> Array Realized
everything r = [ r ] <> Array.concatMap everything (children r)

suite :: Effect Unit
suite = do
  log "render: no band folds over itself (LiesFlat), broad ribbons turned back among them"
  let
    broad = defaultMetrics { unit = 60.0 }
    weighty = Sankey \edge -> 1.0 + toNumber (NonEmptyArray.length edge.wires)
  for_ subjects \subject -> do
    let
      p = project Steps subject.flow
      engine = sankey broad weighty
      laid = run engine plainPicture p
    expectNone (subject.name <> ": the Sankey engine at 60 pixels a unit lies flat (" <> show (Array.length (Array.filter (\e -> e.course == Backward) laid.edges)) <> " turned back)")
      (map _.words (promiseFaults LiesFlat plainPicture p laid))
    let
      unfoldEngine = unfolding LeftToRight broad weighty { grouping: [], finest: p }
      unfolded = run unfoldEngine plainPicture p
    expectNone (subject.name <> ": the unfolding engine at 60 pixels a unit lies flat")
      (map _.words (promiseFaults LiesFlat plainPicture p unfolded))
  expect "the made flows include ribbons turned back broader than the Sankey engine's old turn (two of its gaps' reach)"
    ( Array.any
        ( \subject ->
            let laid = run (sankey broad weighty) plainPicture (project Steps subject.flow)
            in Array.any (\e -> e.course == Backward && drawnBreadth e.route > broad.layerGap) laid.edges
        )
        subjects
    )

  log "render: a band a stroke would fold is swept, even where strokes are asked for"
  for_ subjects \subject -> do
    let
      laid = run (sankey broad weighty) plainPicture (project Steps subject.flow)
      folds e = case e.route of
        Ribbon ribbon -> e.course == Forward && ribbon.ink == Band && ribbon.breadth > 3.0
        _ -> false
      drawn = realize (treeWith plainDress plainDecoration laid)
      paths = case drawn of
        Right roots -> Array.filter (hasClass "flow-edge") (Array.concatMap everything roots)
        Left _ -> []
      sweptOnes = Array.filter (hasClass "flow-swept") paths
    expect (subject.name <> ": every edge drawn carries its breadth (data-breadth), and no swept band is a ribbon turned back")
      (Array.all (\path -> attribute "data-breadth" path /= Nothing) paths && Array.all (\path -> not (hasClass "flow-backward" path)) sweptOnes && Array.length paths == Array.length laid.edges && (Array.length sweptOnes <= Array.length (Array.filter folds laid.edges)))

  log "render: fitted is never smaller than legible"
  for_ (Array.range 1 5) \seed -> do
    let
      m = made seed
      laid = run (sankey defaultMetrics quantity) plainPicture (project Steps m.flow)
      at w = realize (fitted w laid (treeWith plainDress plainDecoration laid))
      widthAt w = case at w of
        Right [ root ] -> attribute "width" root
        _ -> Nothing
    expect ("seed " <> show seed <> ": at a tenth of its width it is drawn at " <> show leastScale <> " of it, and scrolls")
      (widthAt ((laid.width + 4.0) / 10.0) == Just (show ((laid.width + 4.0) * leastScale)))

  log "render: a morph keeps a ribbon's breadth between its ends"
  for_ (Array.range 1 20) \seed -> do
    let
      m = made seed
      p = project Steps m.flow
      sankeyLaid = run (sankey sankeyMetrics quantity) plainPicture p
      unfoldLaid = run (unfolding LeftToRight sankeyMetrics { unit = 9.0 } quantity { grouping: [], finest: p }) plainPicture p
      rankedLaid = run (Ranked.ranked Ranked.defaultOptions) plainPicture p
      frames found = Array.range 0 40 <#> \i -> (frameAt found (toNumber i / 40.0)).layout
      between a b = frames (morph ToRanked a b)
      breadthsAt laid = laid.edges <#> \e -> drawnBreadth e.route
      ribbonsHold a b = Array.all (\frame -> Array.all identity (Array.zipWith (\(Tuple x y) z -> z >= min x y - 1.0e-6) (Array.zip (breadthsAt a) (breadthsAt b)) (breadthsAt frame))) (between a b)
      monotone a b =
        let
          series = Array.transpose (between a b <#> breadthsAt)
        in
          Array.all (\one -> Array.all identity (Array.zipWith (\x y -> y <= x + 1.0e-6) one (Array.drop 1 one)) || Array.all identity (Array.zipWith (\x y -> y >= x - 1.0e-6) one (Array.drop 1 one))) series
    expect ("seed " <> show seed <> ": Sankey to unfolding and back, no ribbon in any of 41 frames is narrower than the narrower of its ends")
      (ribbonsHold sankeyLaid unfoldLaid && ribbonsHold unfoldLaid sankeyLaid)
    expect ("seed " <> show seed <> ": Sankey to ranked lines, every ribbon's breadth goes one way only, from its ribbon to the line")
      (monotone sankeyLaid rankedLaid)

  log "render: the bundled Sankey engine: edges between one pair are one ribbon, each placed"
  for_ (Array.range 1 30) \seed -> do
    let m = made seed
    for_ (cutsOf m.grouping) \closed -> do
      let
        p = project Steps (collapse m.grouping closed m.flow)
        picture = plainPicture { groups = Just { grouping: m.grouping, closed } }
      for_ [ LeftToRight, TopDown ] \direction -> do
        let
          engine = bundled direction sankeyMetrics quantity
          laid = run engine picture p
        expectNone ("seed " <> show seed <> ", " <> show (Set.size closed) <> " closed, " <> show direction <> ": the bundled Sankey engine holds every general law and its four promises")
          (map (\fault -> show fault.law <> ": " <> fault.words) (check engine picture p laid))
  for_ subjects \subject -> do
    let
      p = project Steps subject.flow
      engine = bundled LeftToRight broad weighty
    expectNone (subject.name <> ": bundled at 60 pixels a unit, every law and promise, turned back or not")
      (map (\fault -> show fault.law <> ": " <> fault.words) (check engine plainPicture p (run engine plainPicture p)))

  log "render: the abacus engine"
  for_ (Array.range 1 30) \seed -> do
    let
      m = made seed
      quantityOf edge = sum (NonEmptyArray.last edge.wires).payload
      finest = project Steps m.flow
      worth = worthFor 40 quantityOf finest
      options = defaultOptions worth quantityOf
      engine = abacus options
    for_ (cutsOf m.grouping) \closed -> do
      let
        p = project Steps (collapse m.grouping closed m.flow)
        picture = plainPicture { groups = Just { grouping: m.grouping, closed } }
        found = laidOut options picture p
        laid = found.layout
      expectNone ("seed " <> show seed <> ", " <> show (Set.size closed) <> " closed: the abacus holds every general law, FlowsForward, StaysWithin and LiesFlat (" <> show (Array.length laid.nodes) <> " nodes, " <> show (Array.length laid.outlines) <> " outlines)")
        (map (\fault -> show fault.law <> ": " <> fault.words) (check engine picture p laid))
      expect ("seed " <> show seed <> ", " <> show (Set.size closed) <> " closed: every node has its units, at least one")
        (Array.all (\n -> maybe0 (Map.lookup n.index found.units.byNode)) laid.nodes)
    let
      p = finest
      abacusLaid = run engine plainPicture p
      sankeyLaid = run (sankey sankeyMetrics quantity) plainPicture p
      frames a b = Array.range 0 20 <#> \i -> (frameAt (morph ToRanked a b) (toNumber i / 20.0)).layout
    expect ("seed " <> show seed <> ": Sankey to abacus and back, 21 frames each, nothing lost or doubled")
      (Array.all (intact p) (frames sankeyLaid abacusLaid) && Array.all (intact p) (frames abacusLaid sankeyLaid))
    let
      drawn = realize (treeWith plainDress (abacusDecoration (laidOut options plainPicture p).units 1.0 abacusLaid plainDecoration) abacusLaid)
      counted = case drawn of
        Right roots -> Array.filter (hasClass "flow-abacus") (Array.concatMap everything roots)
        Left _ -> []
    expect ("seed " <> show seed <> ": the tree draws each node's units, as many as the layout has")
      (Array.length counted == Array.length abacusLaid.nodes)
  expect "the abacus's worth is a nice number: no node has more than 40 units at the worth for 40"
    ( Array.all
        ( \seed ->
            let
              m = made seed
              quantityOf edge = sum (NonEmptyArray.last edge.wires).payload
              p = project Steps m.flow
              found = laidOut (defaultOptions (worthFor 40 quantityOf p) quantityOf) plainPicture p
            in
              Array.all (\units -> wholeUnits units <= 40) (Array.fromFoldable (Map.values found.units.byNode))
        )
        (Array.range 1 30)
    )

  log "render: a word is never broken inside"
  let
    narrow = { width: 60.0, size: 12.0, factor: 1.0, most: 3 }
    lines = wrapWords narrow "Transportation sector"
  expect ("\"Transportation sector\" in 60 pixels: " <> show lines <> ": no line ends inside a word, a word too long is cut short with an ellipsis")
    (Array.all (\line -> line == "sector" || String.contains (String.Pattern "…") line) lines && Array.length lines == 2)
  expect "a word that fits is never cut"
    (wrapWords narrow "a b c" == [ "a b c" ])
  where
  maybe0 = case _ of
    Just units -> not (Array.null units)
    Nothing -> false
  sankeyMetrics = defaultMetrics { unit = 4.0 }
