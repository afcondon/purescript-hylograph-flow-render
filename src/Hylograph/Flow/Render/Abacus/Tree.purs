-- | The abacus engine's units drawn in the renderer's HATS tree (0.8).
-- |
-- | The layout (`Hylograph.Flow.Render.Abacus`) is drawn by `Tree.treeWith`
-- | as every engine's is: its wires, outlines, flags and gestures are the
-- | tree's. A node's inside is drawn here (`Decoration.inside`): its units
-- | in a frame, and its name under them. A unit carried into the node is a
-- | bead in the colour of the node it came from; a unit that arose in the
-- | node is a square in the node's own colour; part of a unit is the same,
-- | smaller; a node with nothing in it is one open ring. A colour is the
-- | decoration's for that node (`Mark.colour`), or ink.
-- |
-- | `shown` (0 to 1) is how far the units have faded in: a morph into the
-- | abacus draws the boxes as any engine's until its last stage, and the
-- | units fade in over it, as the ranked table does. At 0 the decoration
-- | is left as it was.
-- |
-- | ```
-- | g.flow-node[data-key] > g.flow-inside > g.flow-abacus[data-units][data-worth]
-- |   > rect.flow-abacus-frame, g.flow-units[opacity] > rect.flow-unit[data-origin]…, text.flow-label
-- | ```
-- |
-- | `data-units` is how many whole units the node has (a part counts
-- | none), `data-worth` what one is worth.
module Hylograph.Flow.Render.Abacus.Tree
  ( abacusDecoration
  , wholeUnits
  ) where

import Prelude

import Data.Array as Array
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String as String
import Data.Tuple (Tuple(..))
import DataViz.Layout.Abacus (AbacusUnit, Origin(..), UnitMark(..), UnitWorth(..))
import Hylograph.Flow.Render.Abacus (Units)
import Hylograph.Flow.Render.Engine (Layout)
import Hylograph.Flow.Render.Tree (Decoration)
import Hylograph.HATS (ElementType(..), Tree, elem, staticStr)
import Hylograph.HATS.Friendly as Friendly

ink :: String
ink = "#161616"

frameInk :: String
frameInk = "#c9c9c4"

-- | How many whole units there are among some.
wholeUnits :: forall kind. Array (AbacusUnit kind) -> Int
wholeUnits = Array.length <<< Array.filter \u -> case u.mark of
  Whole _ _ -> true
  _ -> false

-- | A decoration that draws each node of the abacus layout as its units,
-- | faded in so far (see the module's header).
abacusDecoration :: forall wire. Units -> Number -> Layout wire -> Decoration wire -> Decoration wire
abacusDecoration units shown laid decoration
  | shown <= 0.0 = decoration
  | otherwise = decoration { inside = \node -> Map.lookup node.key placed <#> drawn }
  where
  placed = Map.fromFoldable (laid.nodes <#> \n -> Tuple n.node.key n)
  colours = Map.fromFoldable (laid.nodes <#> \n -> Tuple n.index (fromMaybe ink (decoration.node n.node).colour))
  colourOf kind = fromMaybe ink (Map.lookup kind colours)
  worthWords = case units.worth of
    UnitWorth w -> show w

  drawn n =
    let
      found = fromMaybe [] (Map.lookup n.index units.byNode)
      own = colourOf n.index
      mark = decoration.node n.node
      unit u =
        let
          local = { x: u.x - n.box.x, y: u.y - n.box.y }
          square className origin colour x y size rx = elem Rect
            [ staticStr "class" className
            , staticStr "data-origin" origin
            , Friendly.x x
            , Friendly.y y
            , Friendly.width size
            , Friendly.height size
            , staticStr "rx" (show rx)
            , Friendly.fill colour
            , Friendly.stroke "none"
            ]
            []
          originName = case _ of
            Carried -> "carried"
            Arising -> "arising"
          roundness origin size = case origin of
            Carried -> size / 2.0
            Arising -> 0.0
        in
          case u.mark of
            Whole origin kind -> square "flow-unit" (originName origin) (colourOf kind) local.x local.y u.size (roundness origin u.size)
            Part origin kind -> square "flow-unit flow-unit-part" (originName origin) (colourOf kind) (local.x + u.size / 4.0) (local.y + u.size / 4.0) (u.size / 2.0) (roundness origin (u.size / 2.0))
            Empty -> elem Rect
              [ staticStr "class" "flow-unit flow-unit-empty"
              , staticStr "data-origin" "none"
              , Friendly.x (local.x + 0.5)
              , Friendly.y (local.y + 0.5)
              , Friendly.width (u.size - 1.0)
              , Friendly.height (u.size - 1.0)
              , staticStr "rx" (show (u.size / 2.0))
              , Friendly.fill "none"
              , Friendly.stroke ink
              , Friendly.strokeWidth 1.0
              ]
              []
      label = elem Text
        [ staticStr "class" "flow-label flow-label-under"
        , Friendly.x 0.0
        , Friendly.y (n.box.height + 10.0)
        , staticStr "dominant-baseline" "central"
        , Friendly.fontSize "11"
        , Friendly.fontWeight "600"
        , Friendly.fill ink
        , staticStr "pointer-events" "none"
        , staticStr "textContent" (clipped mark.label)
        ]
        []
    in
      elem Group
        [ staticStr "class" "flow-abacus"
        , staticStr "data-units" (show (wholeUnits found))
        , staticStr "data-worth" worthWords
        ]
        [ elem Rect
            [ staticStr "class" "flow-abacus-frame"
            , Friendly.x (-1.5)
            , Friendly.y (-1.5)
            , Friendly.width (n.box.width + 3.0)
            , Friendly.height (n.box.height + 3.0)
            , staticStr "rx" "2"
            , Friendly.fill own
            , Friendly.fillOpacity (show (max 0.0 (1.0 - shown) * 0.9))
            , Friendly.stroke frameInk
            , Friendly.strokeWidth 0.75
            ]
            []
        , elem Group [ staticStr "class" "flow-units", staticStr "opacity" (show shown) ] (map unit found <> [ label ])
        ]

-- | A name cut to what fits under a node (28 characters).
clipped :: String -> String
clipped words = if String.length words <= 28 then words else String.take 27 words <> "…"
