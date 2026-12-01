-- | The ranked engine's layout and its table as one HATS tree (0.8): the
-- | lanes, the dots and the outlines drawn by `Tree.treeWith`, as every
-- | engine's layout is, and the table (`Ranked.Table`) drawn in the same
-- | SVG, over the outlines and under the edges (`Dress.beneath`), so that
-- | the two share one row height, one scroll and one scale.
-- |
-- | The dress is the caller's, changed in two ways: nodes are labelled only
-- | where they have room (`Fitted`: a dot has none; its name is the
-- | table's), and an open group's name is written by the table, in its
-- | heading row, not on its outline (`Elsewhere`). Every frame of a morph
-- | between a layered drawing and a ranked one is drawn by this function,
-- | with the table at the frame's opacity: a box that shrinks to a dot
-- | keeps its words while they fit.
-- |
-- | WHAT IS THE RENDERER'S AND WHAT IS THE CALLER'S. The table's rows and
-- | its cells are drawn here, since the kinds of cell (`Cell`: words, a run
-- | mark, a count, a bar on one time scale) are the renderer's; what each
-- | column holds is the caller's (`Column.cell`), as are the decoration's
-- | gestures, which each row tells: a step's row as its element
-- | (`PointedElement`), a heading row as its group (`PointedGroup`), so a
-- | page opens or closes a group by a click on its row wherever it is
-- | clicked.
-- |
-- | What is drawn, for a stylesheet or a test to find:
-- |
-- | ```
-- | g.flow-beneath > g.flow-table[opacity]
-- |   > g.flow-table-heading[data-row][data-group][data-depth] > rect.flow-table-ground, text.flow-table-name
-- |   | g.flow-table-row[data-row][data-key][data-mark?][data-start?][data-end?]
-- |       > rect.flow-table-ground,
-- |         g.flow-cell[data-column] > ( text.flow-cell-words | text.flow-cell-count
-- |                                    | rect.flow-mark[data-mark-of] text.flow-mark-name
-- |                                    | rect.flow-bar[.flow-bar-open] )?   (one for each column)
-- | ```
-- |
-- | `data-key` is the row's element's key (`Tree.keyName`); `data-mark` the
-- | first mark in the row (`markName`); `data-start` and `data-end` the
-- | first bar's, as numbers (`data-end` empty while a step runs).
module Hylograph.Flow.Render.Ranked.Tree
  ( Shown
  , rankedDress
  , rankedTree
  , tableTree
  , markColour
  , clipped
  ) where

import Prelude

import Data.Array as Array
import Data.Int as Int
import Data.Map as Map
import Data.Maybe (Maybe(..), maybe)
import Data.String as String
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Hylograph.Flow (ElementKey)
import Hylograph.Flow.Render.Engine (Layout)
import Hylograph.Flow.Render.Ranked.Table (Cell(..), Mark(..), PlacedColumn, Table, TableRow, barOf, markName)
import Hylograph.Flow.Render.Tree (Decoration, Dress, Gesture(..), GroupNames(..), Labels(..), Pointed(..), groupName, keyName, treeWith)
import Hylograph.HATS (ElementType(..), Tree, elem, forEach, onClick, onMouseEnter, onMouseLeave, staticStr, withBehaviors)
import Hylograph.HATS.Friendly as Friendly

-- | A table, and how far it has faded in: 0, not seen; 1, wholly.
type Shown = { table :: Table, shown :: Number }

-- | The caller's dress, for a ranked drawing: labels only where they fit,
-- | and group names left to the table.
rankedDress :: Dress -> Dress
rankedDress dress = dress { labels = Fitted, groupNames = Elsewhere }

-- | A ranked layout (or a frame of a morph to or from one) with its table.
rankedTree :: forall wire. Dress -> Decoration wire -> Shown -> Layout wire -> Tree
rankedTree dress decoration found laid =
  treeWith ((rankedDress dress) { beneath = dress.beneath <> [ tableTree decoration.notify laid found ] }) decoration laid

ink :: String
ink = "#161616"

softer :: String
softer = "#555555"

-- | A run mark's colour (Okabe and Ito's palette, which holds for the
-- | common kinds of colour blindness): kept grey, rebuilt for a source
-- | vermilion, for a prerequisite orange, running blue, ok bluish green,
-- | failed red, skipped paper (with a grey edge).
markColour :: Mark -> String
markColour = case _ of
  Kept -> "#b8b8b8"
  RebuiltForSource -> "#d55e00"
  RebuiltForPrerequisite -> "#e69f00"
  Running -> "#0072b2"
  Ok -> "#009e73"
  Failed -> "#c0392b"
  Skipped -> "#ffffff"

-- | Words cut to what a column of this breadth holds at 12 px, roughly
-- | (6.6 px a letter), with an ellipsis where they are cut.
clipped :: Number -> String -> String
clipped width words =
  let
    most = Int.floor (width / 6.6)
  in
    if String.length words <= most then words else String.take (max 1 (most - 1)) words <> "…"

-- | The table, in the layout's coordinates, each row telling the
-- | decoration's gestures. The layout gives each row's element its key.
tableTree :: forall wire. (Gesture -> Pointed -> Effect Unit) -> Layout wire -> Shown -> Tree
tableTree notify laid found =
  elem Group
    [ staticStr "class" "flow-table"
    , staticStr "opacity" (show found.shown)
    ]
    [ forEach "flow-table-rows" Group t.rows rowKey rowMark ]
  where
  t = found.table

  keys = Map.fromFoldable (laid.nodes <#> \n -> Tuple n.index n.node.key)

  keyOf :: TableRow -> Maybe ElementKey
  keyOf r = Array.head r.nodes >>= \index -> Map.lookup index keys

  rowKey :: TableRow -> String
  rowKey r = case r.heading of
    Just heading -> "heading:" <> groupName heading.group
    Nothing -> maybe ("row:" <> show r.row) keyName (keyOf r)

  gestures pointed =
    [ onClick (notify Clicked pointed)
    , onMouseEnter (notify Entered pointed)
    , onMouseLeave (notify Left pointed)
    ]

  -- the whole row, so that a click anywhere on it is the row's: shaded on
  -- every other row
  ground :: TableRow -> Tree
  ground r =
    elem Rect
      [ staticStr "class" "flow-table-ground"
      , Friendly.x t.x
      , Friendly.y r.y
      , Friendly.width t.width
      , Friendly.height r.height
      , Friendly.fill (if r.row `mod` 2 == 1 then "#f7f7f5" else "none")
      , staticStr "pointer-events" "all"
      ]
      []

  baseline :: TableRow -> Number
  baseline r = r.y + r.height - 7.0

  rowMark :: TableRow -> Tree
  rowMark r = case r.heading of
    Just heading ->
      withBehaviors (gestures (PointedGroup heading.group)) $
        elem Group
          [ staticStr "class" "flow-table-heading"
          , staticStr "data-row" (show r.row)
          , staticStr "data-group" (groupName heading.group)
          , staticStr "data-depth" (show heading.depth)
          ]
          [ ground r
          , elem Text
              [ staticStr "class" "flow-table-name"
              , Friendly.x (t.x + 2.0 + Int.toNumber heading.depth * 8.0)
              , Friendly.y (baseline r)
              , Friendly.fontSize "12"
              , Friendly.fontWeight "700"
              , Friendly.fill ink
              , staticStr "pointer-events" "none"
              , staticStr "textContent" heading.name
              ]
              []
          ]
    Nothing ->
      let
        key = keyOf r
        marks = Array.mapMaybe (case _ of
          Marked m -> Just m
          _ -> Nothing) r.cells
        bars = Array.mapMaybe (case _ of
          Timed bar -> Just bar
          _ -> Nothing) r.cells
        said = case key of
          Just element -> withBehaviors (gestures (PointedElement element))
          Nothing -> identity
      in
        said $
          elem Group
            ( [ staticStr "class" "flow-table-row"
              , staticStr "data-row" (show r.row)
              ]
                <> (case key of
                  Just element -> [ staticStr "data-key" (keyName element) ]
                  Nothing -> [])
                <> (case Array.head marks of
                  Just m -> [ staticStr "data-mark" (markName m) ]
                  Nothing -> [])
                <> (case Array.head bars of
                  Just bar -> [ staticStr "data-start" (show bar.start), staticStr "data-end" (maybe "" show bar.end) ]
                  Nothing -> [])
            )
            ([ ground r ] <> Array.zipWith (cellOf r) t.columns r.cells)

  -- a group for each column, whatever its cell, so that a row redrawn
  -- finds each cell in its place
  cellOf :: TableRow -> PlacedColumn -> Cell -> Tree
  cellOf r c cell = elem Group [ staticStr "class" "flow-cell", staticStr "data-column" c.name ] (cellMarks r c cell)

  words :: String -> TableRow -> PlacedColumn -> String -> String -> Tree
  words className r c colour content =
    elem Text
      [ staticStr "class" className
      , Friendly.x (c.x + 2.0)
      , Friendly.y (baseline r)
      , Friendly.fontSize "12"
      , Friendly.fill colour
      , staticStr "pointer-events" "none"
      , staticStr "textContent" (clipped c.width content)
      ]
      []

  cellMarks :: TableRow -> PlacedColumn -> Cell -> Array Tree
  cellMarks r c = case _ of
    Blank -> []
    Words said -> [ words "flow-cell-words" r c ink said ]
    Counted said -> [ words "flow-cell-count" r c softer said ]
    Marked m ->
      [ elem Rect
          [ staticStr "class" "flow-mark"
          , staticStr "data-mark-of" (markName m)
          , Friendly.x (c.x + 2.0)
          , Friendly.y (r.y + r.height / 2.0 - 4.0)
          , Friendly.width 8.0
          , Friendly.height 8.0
          , Friendly.fill (markColour m)
          , Friendly.stroke (if m == Skipped then "#999999" else markColour m)
          , staticStr "pointer-events" "none"
          ]
          []
      , elem Text
          [ staticStr "class" "flow-mark-name"
          , Friendly.x (c.x + 14.0)
          , Friendly.y (baseline r)
          , Friendly.fontSize "11"
          , Friendly.fill "#333333"
          , staticStr "pointer-events" "none"
          , staticStr "textContent" (markName m)
          ]
          []
      ]
    Timed bar ->
      let
        at = barOf t c bar
      in
        [ elem Rect
            [ staticStr "class" (if bar.end == Nothing then "flow-bar flow-bar-open" else "flow-bar")
            , Friendly.x (c.x + at.from)
            , Friendly.y (r.y + 6.0)
            , Friendly.width (at.to - at.from)
            , Friendly.height (r.height - 12.0)
            , Friendly.fill (if bar.end == Nothing then "#0072b2" else softer)
            , staticStr "pointer-events" "none"
            ]
            []
        ]
