-- | The table beside the ranked engine's lanes (0.8): one row of it for
-- | each row of the lanes, at the same height, so that the two share one
-- | row height and one scroll. Pure: what each cell says, and where. It is
-- | drawn by `Hylograph.Flow.Render.Ranked.Tree` (0.8), in the same HATS
-- | tree as the lanes.
-- |
-- | The columns are the caller's (`Column`): a name, a breadth, and what a
-- | row's cell says given the nodes of the row (its node, and the items
-- | folded into it). A row that is an open group's name has no cells: its
-- | name is drawn across the table. The kinds of cell are the ones a run
-- | needs (`Cell`): words, a run mark, a count, and a bar on one time scale
-- | for the whole table (`Timed`), whose span the table works out from
-- | every bar in it (`span`).
module Hylograph.Flow.Render.Ranked.Table
  ( Mark(..)
  , markName
  , Cell(..)
  , Column
  , PlacedColumn
  , TableRow
  , Table
  , table
  , barOf
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, maximum, minimum)
import Data.Maybe (Maybe(..), fromMaybe)
import Hylograph.Flow (GroupId)
import Hylograph.Flow.Render.Ranked (Entry(..), Plan, Spacing, tableLeft, tableRows)

-- | What became of a step in a run. The first three are a build's: kept
-- | (from the cache), rebuilt because its own source changed, rebuilt
-- | because something it reads was. The last four are a run's as its lines
-- | say: running, ok, failed, skipped.
data Mark
  = Kept
  | RebuiltForSource
  | RebuiltForPrerequisite
  | Running
  | Ok
  | Failed
  | Skipped

derive instance Eq Mark

instance Show Mark where
  show = markName

markName :: Mark -> String
markName = case _ of
  Kept -> "kept"
  RebuiltForSource -> "rebuilt for a source"
  RebuiltForPrerequisite -> "rebuilt for a prerequisite"
  Running -> "running"
  Ok -> "ok"
  Failed -> "failed"
  Skipped -> "skipped"

-- | What a cell says. `Timed`: a bar from `start` to `end` on the table's
-- | one time scale; no end for a step still running (drawn to the latest
-- | moment the table knows).
data Cell
  = Blank
  | Words String
  | Marked Mark
  | Counted String
  | Timed { start :: Number, end :: Maybe Number }

derive instance Eq Cell

instance Show Cell where
  show = case _ of
    Blank -> "Blank"
    Words words -> "(Words " <> show words <> ")"
    Marked mark -> "(Marked " <> show mark <> ")"
    Counted count -> "(Counted " <> show count <> ")"
    Timed bar -> "(Timed " <> show bar.start <> " " <> show bar.end <> ")"

-- | A column the caller gives: its name, its breadth, and the cell of a row
-- | made of these nodes (indices in the projection: the row's node first,
-- | then any items folded into it).
type Column = { name :: String, width :: Number, cell :: Array Int -> Cell }

type PlacedColumn = { name :: String, x :: Number, width :: Number }

-- | A row of the table: where it is, and either the group's name it is
-- | (`heading`, with its group and depth) or its cells, one for each
-- | column.
type TableRow = { row :: Int, y :: Number, height :: Number, heading :: Maybe { group :: GroupId, name :: String, depth :: Int }, nodes :: Array Int, cells :: Array Cell }

-- | `x`: where the table begins, right of the last lane. `span`: the
-- | earliest start and the latest moment of every bar, where there are
-- | bars.
type Table = { x :: Number, width :: Number, columns :: Array PlacedColumn, rows :: Array TableRow, span :: Maybe { start :: Number, end :: Number } }

-- | The table for a plan, at the spacing its layout was made at.
table :: Spacing -> Plan -> Array Column -> Table
table spacing found given =
  { x: left
  , width: foldl (\sum column -> sum + column.width) 0.0 given
  , columns: placed
  , rows
  , span: case minimum starts, maximum latest of
      Just start, Just end -> Just { start, end }
      _, _ -> Nothing
  }
  where
  left = tableLeft spacing found
  placed = (foldl (\acc column -> { at: acc.at + column.width, out: Array.snoc acc.out { name: column.name, x: acc.at, width: column.width } }) { at: left, out: [] } given).out
  rows = tableRows spacing found <#> \row ->
    { row: row.row
    , y: row.y
    , height: row.height
    , heading: case row.entry of
        Heading heading -> Just { group: heading.group, name: heading.name, depth: heading.depth }
        Element _ -> Nothing
    , nodes: row.nodes
    , cells: case row.entry of
        Heading _ -> []
        Element _ -> given <#> \column -> column.cell row.nodes
    }
  bars = rows >>= \row -> Array.mapMaybe (case _ of
    Timed bar -> Just bar
    _ -> Nothing) row.cells
  starts = map _.start bars
  latest = bars <#> \bar -> fromMaybe bar.start bar.end

-- | Where a bar is drawn in a column of a table: from and to, in pixels
-- | from the column's left. A bar with no end runs to the end of the span.
-- | A span of no length puts every bar at the left, a pixel broad.
barOf :: Table -> PlacedColumn -> { start :: Number, end :: Maybe Number } -> { from :: Number, to :: Number }
barOf found column bar = case found.span of
  Just span | span.end > span.start ->
    let
      room = column.width - 4.0
      at time = 2.0 + room * (time - span.start) / (span.end - span.start)
      from = at bar.start
    in
      { from, to: max (from + 1.0) (at (fromMaybe span.end bar.end)) }
  _ -> { from: 2.0, to: 3.0 }
