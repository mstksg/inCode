module Knot
  ( Mode(..)
  , FeedbackOutcome(..)
  , StepKind(..)
  , Step
  , EdgeKind(..)
  , EdgeOrigin(..)
  , Edge
  , ValidationError(..)
  , Reduction
  , Example
  , Clause
  , parseMode
  , modeName
  , outcomeName
  , edgeKindName
  , edgeInfo
  , toReduction
  , fromReduction
  , stepOutput
  , hasFeedback
  , defaultInput
  , defaultPeriod
  , maxInputLength
  , examples
  , clausesFor
  , pitch
  , radius
  , inputY
  , resultY
  , aliasY
  , diagramHeight
  , colX
  , tone
  , validate
  , validationError
  , traceSteps
  , trace
  , dependencies
  , describe
  , ruleHighlight
  , statusMessage
  ) where

import Prelude

import Control.Alternative (guard)
import Data.Array as Array
import Data.Either (Either(..))
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.String.CodeUnits as String
import Data.Tuple (Tuple(..))

data Mode
  = Compare
  | Backfill
  | Fused

derive instance eqMode :: Eq Mode

parseMode :: String -> Mode
parseMode = case _ of
  "compare" -> Compare
  "backfill" -> Backfill
  _ -> Fused

modeName :: Mode -> String
modeName = case _ of
  Compare -> "compare"
  Backfill -> "backfill"
  Fused -> "fused"

data FeedbackOutcome
  = BackfillOutcome
  | ConsistentOutcome
  | UnconstrainedOutcome
  | ConflictOutcome

derive instance eqFeedbackOutcome :: Eq FeedbackOutcome

outcomeName :: FeedbackOutcome -> String
outcomeName = case _ of
  BackfillOutcome -> "backfill"
  ConsistentOutcome -> "consistent"
  UnconstrainedOutcome -> "unconstrained"
  ConflictOutcome -> "conflict"

parseOutcome :: String -> FeedbackOutcome
parseOutcome = case _ of
  "backfill" -> BackfillOutcome
  "consistent" -> ConsistentOutcome
  "unconstrained" -> UnconstrainedOutcome
  _ -> ConflictOutcome

data StepKind
  = PrefixStep
  | FeedbackStep
      { feedback :: String
      , output :: String
      , outcome :: FeedbackOutcome
      }

type Step =
  { index :: Int
  , input :: String
  , kind :: StepKind
  }

stepOutput :: Step -> String
stepOutput step = case step.kind of
  PrefixStep -> step.input
  FeedbackStep s -> s.output

stepConflict :: Step -> Boolean
stepConflict step = case step.kind of
  PrefixStep -> false
  FeedbackStep s -> s.outcome == ConflictOutcome

hasFeedback :: Step -> Boolean
hasFeedback step = case step.kind of
  PrefixStep -> false
  FeedbackStep _ -> true

type Reduction =
  { index :: Int
  , input :: String
  , feedback :: String
  , output :: String
  , rule :: String
  , conflict :: Boolean
  }

toReduction :: Step -> Reduction
toReduction step = case step.kind of
  PrefixStep ->
    { index: step.index
    , input: step.input
    , feedback: ""
    , output: step.input
    , rule: "prefix"
    , conflict: false
    }
  FeedbackStep s ->
    { index: step.index
    , input: step.input
    , feedback: s.feedback
    , output: s.output
    , rule: outcomeName s.outcome
    , conflict: s.outcome == ConflictOutcome
    }

fromReduction :: Reduction -> Step
fromReduction r =
  { index: r.index
  , input: r.input
  , kind:
      if r.rule == "prefix" then
        PrefixStep
      else
        FeedbackStep
          { feedback: r.feedback
          , output: r.output
          , outcome: parseOutcome r.rule
          }
  }

type Example =
  { name :: String
  , input :: String
  , period :: Int
  }

type Clause =
  { rule :: String
  , line :: String
  }

data EdgeKind
  = Selected
  | Conflicting
  | Comparison
  | Inspection

derive instance eqEdgeKind :: Eq EdgeKind

edgeKindName :: EdgeKind -> String
edgeKindName = case _ of
  Selected -> "selected"
  Conflicting -> "conflicting"
  Comparison -> "comparison"
  Inspection -> "inspection"

data EdgeOrigin
  = TopOrigin
  | BottomOrigin

type Edge =
  { origin :: EdgeOrigin
  , kind :: EdgeKind
  , value :: String
  }

edgeInfo :: Edge -> { from :: Int, to :: Int, value :: String, kind :: EdgeKind, row :: String }
edgeInfo edge = case edge.origin of
  TopOrigin ->
    { from: inputY + radius + 2
    , to: resultY - radius - 2
    , value: edge.value
    , kind: edge.kind
    , row: "input"
    }
  BottomOrigin ->
    { from: aliasY - radius - 2
    , to: resultY + radius + 3
    , value: edge.value
    , kind: edge.kind
    , row: "alias"
    }

data ValidationError
  = InvalidInput
  | InvalidPeriod Int

defaultInput :: String
defaultInput = "?g?rgy?g?rgb"

defaultPeriod :: Int
defaultPeriod = 3

maxInputLength :: Int
maxInputLength = 128

examples :: Array Example
examples =
  [ { name: "Period 3 conflict", input: defaultInput, period: 3 }
  , { name: "Period 3 compatible", input: "?g?rgy?g?rgy", period: 3 }
  , { name: "Wildcard tileable", input: "rgb?g?", period: 3 }
  , { name: "3-hop backfill conflict", input: "r?g????????b", period: 3 }
  , { name: "Prefix wildcard", input: "?g?r?y?g?b", period: 3 }
  , { name: "Early stop (period 3)", input: "rgyr?b??????", period: 3 }
  , { name: "Short period 3 match", input: "rg?r?g?", period: 3 }
  , { name: "Short period 2 conflict", input: "rg?r?g?", period: 2 }
  , { name: "Period 4 conflict", input: "???r???r???b", period: 4 }
  , { name: "All unknowns", input: "????????", period: 3 }
  , { name: "Immediate conflict", input: "ab", period: 1 }
  , { name: "Early conflict", input: "ab??????", period: 1 }
  ]

clauses :: Array Clause
clauses =
  [ { rule: "backfill", line: "pick '?' p = p -- backfill please" }
  , { rule: "", line: "pick r p" }
  , { rule: "consistent", line: "  | r == p = r -- consistent" }
  , { rule: "unconstrained", line: "  | p == '?' = r -- nothing to conflic with" }
  , { rule: "conflict", line: "  | otherwise = '!' -- conflict" }
  ]

clausesFor :: Mode -> Array Clause
clausesFor = case _ of
  Compare -> []
  Backfill ->
    [ { rule: "backfill", line: "pick '?' p = p -- backfill please" }
    , { rule: "input", line: "pick r   _ = r" }
    ]
  Fused -> clauses

pitch :: Int
pitch = 40

radius :: Int
radius = 14

inputY :: Int
inputY = 29

resultY :: Int
resultY = 103

aliasY :: Int
aliasY = 190

diagramHeight :: Mode -> Int
diagramHeight = case _ of
  Compare -> 143
  _ -> 226

colX :: Int -> Int
colX column = pitch * column + 20

tone :: String -> String
tone = case _ of
  "?" -> "unknown"
  "!" -> "error"
  "·" -> "pending"
  "r" -> "red"
  "g" -> "green"
  "y" -> "yellow"
  "b" -> "blue"
  _ -> "known"

isInputChar :: Char -> Boolean
isInputChar c =
  c == '?'
    || (c >= 'a' && c <= 'z')
    || (c >= 'A' && c <= 'Z')
    || (c >= '0' && c <= '9')

digitMap :: Map Char Int
digitMap = Map.fromFoldable $ Array.mapWithIndex (flip Tuple) [ '0', '1', '2', '3', '4', '5', '6', '7', '8', '9' ]

parsePositiveInt :: String -> Maybe Int
parsePositiveInt s =
  guard (not (Array.null chars)) *> go 0 chars
  where
  chars = String.toCharArray s
  go acc cs = case Array.uncons cs of
    Nothing -> if acc >= 1 then Just acc else Nothing
    Just { head, tail } -> case Map.lookup head digitMap of
      Nothing -> Nothing
      Just d -> go (acc * 10 + d) tail

validate :: String -> String -> Either ValidationError Int
validate input periodStr = do
  unless validInput (Left InvalidInput)
  unless validPeriod (Left (InvalidPeriod len))
  pure period
  where
  len = String.length input
  validInput = len >= 1 && len <= maxInputLength && Array.all isInputChar (String.toCharArray input)
  period = case parsePositiveInt periodStr of
    Just p -> p
    Nothing -> 0
  validPeriod = period >= 1 && period <= len

validationError :: ValidationError -> String
validationError = case _ of
  InvalidInput -> "Enter 1–" <> show maxInputLength <> " letters, digits or question marks."
  InvalidPeriod len -> "Choose a period from 1 to " <> show len <> "."

-- The UI reserves '?' for unknowns and '!' for a failed comparison.
trace :: String -> String -> Int -> Array Reduction
trace modeStr input period = map toReduction (traceSteps (parseMode modeStr) input period)

traceSteps :: Mode -> String -> Int -> Array Step
traceSteps mode input period
  | period <= 0 = []
  | otherwise = go 0 []
      where
      chars = map String.singleton (String.toCharArray input)

      go index history = case Array.index chars index of
        Nothing -> history
        Just current -> step
          where
          prior = case mode of
            Compare -> chars
            _ -> map stepOutput history
          reduction = case Array.index prior (index - period) of
            Nothing -> { index, input: current, kind: PrefixStep }
            Just feedback -> reduceStep mode index current feedback
          next = Array.snoc history reduction
          step = if stepConflict reduction then next else go (index + 1) next

reduceStep :: Mode -> Int -> String -> String -> Step
reduceStep mode index input feedback =
  { index, input, kind: FeedbackStep { feedback, output, outcome } }
  where
  outcome
    | input == "?" = BackfillOutcome
    | input == feedback = ConsistentOutcome
    | feedback == "?" = UnconstrainedOutcome
    | otherwise = ConflictOutcome
  output = case mode of
    Compare -> input
    _ | input == "?" -> feedback
    Fused | outcome == ConflictOutcome -> "!"
    _ -> input

dependencies :: Mode -> Step -> Array Edge
dependencies mode step = case step.kind of
  PrefixStep -> case mode of
    Compare -> []
    _ -> [ { origin: TopOrigin, kind: Selected, value: step.input } ]
  FeedbackStep s -> case mode of
    Compare ->
      [ { origin: TopOrigin, kind: if s.outcome == ConflictOutcome then Conflicting else Comparison, value: step.input } ]
    _
      | s.outcome == BackfillOutcome ->
          [ { origin: BottomOrigin, kind: Selected, value: s.feedback } ]
      | s.outcome == ConflictOutcome && mode == Fused ->
          [ { origin: TopOrigin, kind: Conflicting, value: step.input }
          , { origin: BottomOrigin, kind: Conflicting, value: s.feedback }
          ]
      | otherwise ->
          [ { origin: TopOrigin, kind: Selected, value: step.input }
          , { origin: BottomOrigin, kind: Inspection, value: s.feedback }
          ]

describe :: Mode -> Step -> String
describe mode step = case step.kind of
  PrefixStep -> case mode of
    Compare -> ""
    _ -> "res[" <> show step.index <> "] = '" <> step.input <> "'"
  FeedbackStep s -> case mode of
    Compare ->
      "match '" <> step.input <> "' '" <> s.feedback <> "' = "
        <> if s.outcome == ConflictOutcome then "False" else "True"
    _ ->
      "pick '" <> step.input <> "' '" <> s.feedback <> "' = '" <> s.output <> "'"

ruleHighlight :: Mode -> Step -> String
ruleHighlight mode step = case step.kind of
  PrefixStep -> "prefix"
  FeedbackStep s -> case mode of
    Backfill | s.outcome /= BackfillOutcome -> "input"
    _ -> outcomeName s.outcome

statusMessage :: Mode -> Int -> Int -> Maybe Step -> String
statusMessage mode traceLength cursor = case _ of
  Nothing -> "Ready to evaluate."
  Just step ->
    "Index " <> show step.index <> ". " <> body step.kind
  where
  body = case _ of
    PrefixStep -> case mode of
      Compare -> "No earlier character to compare."
      _ -> "Taken from the prefix."
    FeedbackStep s
      | s.outcome == ConflictOutcome -> case mode of
          Fused -> "Conflict. notElem stops here."
          _ -> "Conflict. The compatibility check stops here."
      | cursor == traceLength -> case mode of
          Compare -> "Every adjacent comparison passed."
          _ -> "Compatible. Reached the end of the input."
      | otherwise -> case s.outcome of
          BackfillOutcome -> case mode of
            Compare -> "Wildcard in the input."
            _ -> "Backfilled from res."
          ConsistentOutcome -> "The characters agree."
          UnconstrainedOutcome -> "The earlier character is unknown."
          ConflictOutcome -> ""
