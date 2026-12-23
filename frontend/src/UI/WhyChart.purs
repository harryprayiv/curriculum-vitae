module UI.WhyChart
  ( chart
  , gateChart
  , funnelChart
  ) where

import Prelude

import Data.Array (any, filter, find, findIndex, length, mapWithIndex, null, takeWhile)
import Data.Foldable (foldl)
import Data.Int (toNumber)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Number (sqrt)
import Data.String (length, take) as String
import DataViz.Layout.Sankey.Compute (computeLayoutWithConfig)
import DataViz.Layout.Sankey.Path (generateLinkPath)
import DataViz.Layout.Sankey.Types (LinkCSVRow, SankeyNode, defaultSankeyConfig)
import DataViz.Layout.Sankey.Types as Sankey
import Deku.Core (Nut)
import Deku.DOM as D
import Deku.DOM.Attributes as DA
import Deku.DOM.Self as Self
import Effect (Effect)
import Effect.Timer (setTimeout)
import Hylograph.HATS (Tree, elem, forEach, onClick, staticStr, withBehaviors)
import Hylograph.HATS.Friendly (attr, class_, cx, cy, d, height, r, textAnchor, transform, viewBox, width, x, x1, x2, y, y1, y2)
import Hylograph.HATS.InterpreterTick (rerender)
import Hylograph.Internal.Element.Types (ElementType(..))
import Types.Why (ListRef, ListWhy, Step, StepKey(..), StepResult(..), Trace, stepKeyName, stepKeys)

-- The two pictures on the Why page, drawn with Hylograph.
--
-- Both are plain functions from an answer the backend gave to a Hylograph
-- tree. Nothing here decides anything about the document: the backend
-- has already said which check stopped what. Colours come from the
-- stylesheet through class names, so the pictures follow day and night.

-- A place on the page that holds one Hylograph tree. Each new tree mounts
-- a new element, and mounting draws it. The drawing waits one turn of the
-- event loop because the element is not in the document yet while Deku
-- is still building it.
chart :: String -> Tree -> Nut
chart name tree =
  D.div
    [ DA.klass_ "why-chart"
    , DA.id_ name
    , Self.self_ \_ -> void (setTimeout 0 (void (rerender ("#" <> name) tree)))
    ]
    []

label :: String -> String -> Number -> Number -> String -> Tree
label klass anchor px py words =
  elem Text [ class_ klass, textAnchor anchor, x px, y py, staticStr "textContent" words ] []

short :: Int -> String -> String
short n s = if String.length s > n then String.take (n - 1) s <> "\x2026" else s

-- One row per place the item could be printed, one column per check.
-- A filled dot passed, the marked dot is the check that stopped the item,
-- a hollow dot was not reached or does not apply.
gateChart :: (ListRef -> Effect Unit) -> Array Trace -> Tree
gateChart pick traces =
  elem SVG
    [ viewBox 0.0 0.0 total tall, attr "style" ("max-width:" <> show total <> "px"), class_ "gates" ]
    [ forEach "heads" Text (mapWithIndex (\i k -> { i, k }) columns) (stepKeyName <<< _.k) \c ->
        label "gate-head" "middle" (columnX c.i) 30.0 (shortTitle c.k)
    , label "gate-head" "start" (columnX (length columns) - 14.0) 30.0 "Result"
    , forEach "rows" Group (mapWithIndex (\i t -> { i, t }) traces) (show <<< _.i) row
    ]
  where
  columns :: Array StepKey
  columns = filter (\k -> any (\t -> any (\s -> s.stepKey == k) t.traceSteps) traces) stepKeys

  labelWide = 250.0
  columnWide = 56.0
  rowTall = 30.0
  headTall = 44.0
  total = labelWide + toNumber (length columns) * columnWide + 84.0
  tall = headTall + toNumber (length traces) * rowTall + 8.0

  columnX :: Int -> Number
  columnX i = labelWide + (toNumber i + 0.5) * columnWide

  columnOf :: StepKey -> Number
  columnOf k = columnX (fromMaybe 0 (findIndex (_ == k) columns))

  row { i, t } =
    let
      -- The checks up to and including the one that stopped the item.
      reached = takeWhile (\s -> s.stepResult /= StepFailed) t.traceSteps
        <> maybe [] pure (find (\s -> s.stepResult == StepFailed) t.traceSteps)
      first = maybe labelWide (columnOf <<< _.stepKey) (find (const true) reached)
      last = foldl (\_ s -> columnOf s.stepKey) first reached
    in
      withBehaviors [ onClick (pick t.traceList) ] $
        elem Group
          [ transform ("translate(0," <> show (headTall + toNumber i * rowTall) <> ")")
          , class_ (if t.traceShown then "gate-row printed" else "gate-row left-out")
          ]
          ( [ elem Rect [ class_ "gate-hit", x 0.0, y 0.0, width total, height rowTall ] []
            , label "gate-name" "start" 6.0 19.0 (short 36 t.traceName)
            , elem Line [ class_ "gate-line", x1 first, y1 15.0, x2 last, y2 15.0 ] []
            ]
              <> map dot t.traceSteps
              <>
                [ label "gate-result" "start" (columnX (length columns) - 14.0) 19.0
                    (if t.traceShown then "Printed" else "Left out")
                ]
          )

  dot :: Step -> Tree
  dot s =
    elem Circle
      [ class_ case s.stepResult of
          StepPassed -> "gate passed"
          StepFailed -> "gate failed"
          StepSkipped -> "gate skipped"
      , cx (columnOf s.stepKey)
      , cy 15.0
      , r (if s.stepResult == StepFailed then 8.0 else 6.0)
      ]
      [ elem Title [ staticStr "textContent" (s.stepTitle <> (if s.stepDetail == "" then "" else ". " <> s.stepDetail)) ] [] ]

shortTitle :: StepKey -> String
shortTitle = case _ of
  StepSwitch -> "On"
  StepParent -> "Under"
  StepSelf -> "Itself"
  StepKind -> "Kind"
  StepAgreed -> "Agreed"
  StepWeight -> "Weight"
  StepEvidence -> "Shown"
  StepListExcluded -> "Removed"
  StepExcluded -> "Excluded"
  StepRule -> "Tags"
  StepDays -> "Days"
  StepElsewhere -> "Once"
  StepLimit -> "Limit"
  StepText -> "Text"
  StepUnexplained -> "?"

type FlowNode = { name :: String, words :: String, klass :: String, key :: Maybe StepKey }

-- One list as a flow: everything that could be in it enters on the left,
-- each check that stops something sends a ribbon down to a box naming the
-- check, and what is left on the right is what the document prints.
-- Ribbon widths are the square root of the counts, so that five printed
-- entries stay visible beside two thousand of the wrong kind. The counts
-- themselves are written on the boxes.
funnelChart :: (StepKey -> Effect Unit) -> ListWhy -> Tree
funnelChart pick list =
  if null flow.links then
    elem SVG [ viewBox 0.0 0.0 wide 40.0, attr "style" ("max-width:" <> show wide <> "px"), class_ "flow" ]
      [ label "flow-name" "start" 4.0 24.0 "No check stopped anything in this list." ]
  else
    elem SVG [ viewBox 0.0 0.0 wide tall, attr "style" ("max-width:" <> show wide <> "px"), class_ "flow" ]
      [ forEach "ribbons" Path layout.links (\l -> show l.index) \l ->
          elem Path [ class_ ("ribbon " <> klassOf l.targetIndex), d (generateLinkPath layout.nodes l) ] []
      , forEach "boxes" Group layout.nodes _.name \n ->
          let
            info = fromMaybe { name: n.name, words: n.name, klass: "kept", key: Nothing } (find (\f -> f.name == n.name) flow.nodes)
            left = n.x0 > wide * 0.6
            box =
              elem Group [ class_ ("box " <> info.klass) ]
                [ elem Rect [ x n.x0, y n.y0, width (n.x1 - n.x0), height (max 2.0 (n.y1 - n.y0)) ] []
                , label "flow-name" (if left then "end" else "start") (if left then n.x0 - 6.0 else n.x1 + 6.0) ((n.y0 + n.y1) / 2.0 + 4.0) info.words
                ]
          in
            case info.key of
              Just key -> withBehaviors [ onClick (pick key) ] box
              Nothing -> box
      ]
  where
  wide = 940.0
  tall = 340.0

  layout = computeLayoutWithConfig flow.links
    ( (defaultSankeyConfig wide tall)
        { alignment = Sankey.Left
        , nodePadding = 26.0
        , nodeWidth = 12.0
        , extent = { x0: 4.0, y0: 8.0, x1: wide - 250.0, y1: tall - 12.0 }
        }
    )

  klassOf :: Sankey.NodeID -> String
  klassOf target = fromMaybe "kept" do
    n <- find (\node -> node.index == target) (layout.nodes :: Array SankeyNode)
    info <- find (\f -> f.name == n.name) flow.nodes
    pure info.klass

  considered = maybe 0 _.stageReached (find (const true) list.listWhyStages)

  flow :: { current :: String, alive :: Boolean, links :: Array LinkCSVRow, nodes :: Array FlowNode }
  flow = finish (foldl step start (mapWithIndex (\i s -> { i, s }) list.listWhyStages))

  start =
    { current: "start"
    , alive: true
    , links: []
    , nodes: [ { name: "start", words: "Considered: " <> show considered, klass: "kept", key: Nothing } ]
    }

  step acc { i, s }
    | s.stageStoppedCount == 0 = acc
    | otherwise =
        let
          stop = "stop" <> show i
          pass = "pass" <> show i
          stopped =
            { links: acc.links <> [ { s: acc.current, t: stop, v: sqrt (toNumber s.stageStoppedCount) } ]
            , nodes: acc.nodes <> [ { name: stop, words: show s.stageStoppedCount <> " stopped: " <> shortTitle s.stageKey, klass: "stopped", key: Just s.stageKey } ]
            }
        in
          if s.stagePassed == 0 then acc { alive = false, links = stopped.links, nodes = stopped.nodes }
          else
            { current: pass
            , alive: true
            , links: stopped.links <> [ { s: acc.current, t: pass, v: sqrt (toNumber s.stagePassed) } ]
            , nodes: stopped.nodes <> [ { name: pass, words: show s.stagePassed <> " left", klass: "kept", key: Nothing } ]
            }

  -- The last box of the kept line is what the document prints.
  finish acc =
    acc
      { nodes = acc.nodes <#> \n ->
          if acc.alive && n.name == acc.current && n.name /= "start" then n { words = "Printed: " <> show (length list.listWhyPrinted), klass = "printed" }
          else n
      }
