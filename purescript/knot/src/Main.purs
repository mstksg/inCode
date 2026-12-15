module Main where

import Prelude

import Control.Alternative as Alternative
import Control.Monad.Maybe.Trans (MaybeT(..), runMaybeT)
import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (fold, for_)
import Data.Function.Uncurried (Fn2, Fn3, Fn6, mkFn2, mkFn3, mkFn6)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.String.CodeUnits as StringCU
import Data.Traversable (sequence, traverse)
import Effect (Effect)
import Effect.Class (class MonadEffect, liftEffect)
import Fibs (FibStep, fibsClauses, traceFibs)
import Foreign as Foreign
import Knot
  ( Clause
  , EdgeKind(..)
  , Example
  , Reduction
  , ValidationError(..)
  , clausesFor
  , defaultInput
  , defaultPeriod
  , dependencies
  , describe
  , edgeInfo
  , edgeKindName
  , examples
  , hasFeedback
  , maxInputLength
  , parseMode
  , ruleHighlight
  , statusMessage
  , tone
  , trace
  , validate
  , validationError
  , fromReduction
  )
import Store as Store
import Tiler (CandidateCheck, alphabet, checkCandidate, firstMatch)
import Web.DOM.Document as Document
import Web.DOM.Element as Element
import Web.DOM.NodeList as NodeList
import Web.DOM.ParentNode as ParentNode
import Web.Event.Event (Event, EventType)
import Web.Event.EventTarget (EventTarget, addEventListener, eventListener)
import Web.HTML as Web
import Web.HTML.Event.EventTypes (click)
import Web.HTML.HTMLDocument as HTMLDocument
import Web.HTML.History as History
import Web.HTML.Location as Location
import Web.HTML.Window as Window
import Web.URL as URL
import Web.URL.URLSearchParams as USP

type Model =
  { input :: String
  , period :: Int
  }

type ValidationResult =
  { valid :: Boolean
  , validInput :: Boolean
  , validPeriod :: Boolean
  , period :: Int
  , error :: String
  }

type EdgeView =
  { from :: Int
  , to :: Int
  , value :: String
  , kind :: String
  , row :: String
  , animated :: Boolean
  }

type StepView =
  { column :: Int
  , hasFeedback :: Boolean
  , edges :: Array EdgeView
  , activeRule :: String
  , equation :: String
  , status :: String
  }

type WidgetAPI =
  { maxInputLength :: Int
  , examples :: Array Example
  , clausesFor :: String -> Array Clause
  , fibsClauses :: Array Clause
  , traceFibs :: Int -> Array FibStep
  , tone :: String -> String
  , trace :: Fn3 String String Int (Array Reduction)
  , tilerAlphabet :: String
  , tilerMatch :: String -> String
  , checkCandidate :: Fn2 String String CandidateCheck
  , validate :: Fn2 String String ValidationResult
  , presetIndex :: Fn2 String Int String
  , stepView :: Fn6 String (Array Reduction) Int Int Boolean Boolean StepView
  , setModel :: Fn2 String Int (Effect Unit)
  , subscribe :: (Model -> Effect Unit) -> Effect Unit
  , onReady :: Effect Unit
  }

foreign import mountFigures :: WidgetAPI -> Effect Unit

foreign import preventDefault :: Event -> Effect Unit

main :: Effect Unit
main = do
  doc <- map HTMLDocument.toDocument <<< Window.document =<< Web.window
  initial <- fromMaybe { input: defaultInput, period: defaultPeriod } <$> loadUri doc
  store <- Store.newStore initial
  mountFigures
    { maxInputLength
    , examples
    , clausesFor: clausesFor <<< parseMode
    , fibsClauses
    , traceFibs
    , tone
    , trace: mkFn3 trace
    , tilerAlphabet: alphabet
    , tilerMatch: fromMaybe "" <<< firstMatch
    , checkCandidate: mkFn2 checkCandidate
    , validate: mkFn2 \input periodStr -> case validate input periodStr of
        Right period -> { valid: true, validInput: true, validPeriod: true, period, error: "" }
        Left err -> case err of
          InvalidInput -> { valid: false, validInput: false, validPeriod: true, period: 0, error: validationError err }
          InvalidPeriod _ -> { valid: false, validInput: true, validPeriod: false, period: 0, error: validationError err }
    , presetIndex: mkFn2 \input period ->
        maybe "" show $ Array.findIndex (\ex -> ex.input == input && ex.period == period) examples
    , stepView: mkFn6 \modeStr tr cursor stepIdx showReduction _ ->
        let
          mode = parseMode modeStr
          step = map fromReduction (Array.index tr stepIdx)
          toEdgeView e =
            let
              info = edgeInfo e
            in
              { from: info.from
              , to: info.to
              , value: info.value
              , kind: edgeKindName info.kind
              , row: info.row
              , animated: isAnimated info.kind
              }
        in
          { column: maybe (-1) _.index step
          , hasFeedback: maybe false hasFeedback step
          , edges: maybe [] (map toEdgeView <<< dependencies mode) step
          , activeRule: if showReduction then maybe "" (ruleHighlight mode) step else ""
          , equation: if showReduction then maybe "" (describe mode) step else ""
          , status: statusMessage mode (Array.length tr) cursor step
          }
    , setModel: mkFn2 \input period -> Store.write store { input, period }
    , subscribe: Store.subscribe store
    , onReady: linkify doc (Store.write store)
    }
  where
  isAnimated :: EdgeKind -> Boolean
  isAnimated = case _ of
    Inspection -> false
    _ -> true

parseQueryModel :: USP.URLSearchParams -> Maybe Model
parseQueryModel usp = do
  inp <- USP.get "input" usp
  per <- USP.get "period" usp
  case validate inp per of
    Left _ -> Nothing
    Right period -> Just { input: inp, period }

loadUri :: Document.Document -> Effect (Maybe Model)
loadUri doc =
  runMaybeT do
    loc <- liftEffect $ Window.location =<< Web.window
    usp0 <- liftEffect $ USP.fromString <$> Location.search loc
    model <- maybe Alternative.empty pure $ parseQueryModel usp0
    let
      usp1 = USP.toString $ USP.delete "period" $ USP.delete "input" usp0
    origTitle <-
      MaybeT
        $ traverse HTMLDocument.title (HTMLDocument.fromDocument doc)
    liftEffect do
      basicUrl <-
        fold
          <$> sequence
            [ Location.origin loc
            , Location.pathname loc
            , Location.hash loc
            , pure
                $
                  if StringCU.length usp1 == 0 then
                    usp1
                  else
                    "?" <> usp1
            ]
      hist <- Window.history =<< Web.window
      History.pushState
        (Foreign.unsafeToForeign basicUrl)
        (History.DocumentTitle origTitle)
        (History.URL basicUrl)
        hist
    pure model

linkify :: Document.Document -> (Model -> Effect Unit) -> Effect Unit
linkify doc cb = do
  baseUrl <- (Location.href <=< Window.location) =<< Web.window
  linkElems <-
    ParentNode.querySelectorAll
      (ParentNode.QuerySelector "a.loadknot")
      (Document.toParentNode doc)
  flip traverseNodeList_ linkElems \linkElem ->
    void
      $ runMaybeT do
          liftEffect $ Element.setAttribute "title" "Click to load" linkElem
          href <- MaybeT $ Element.getAttribute "href" linkElem
          usp <- URL.searchParams <$> maybe Alternative.empty pure (URL.fromRelative href baseUrl)
          model <- maybe Alternative.empty pure $ parseQueryModel usp
          liftEffect
            $ onE click (Element.toEventTarget linkElem) \e -> do
                preventDefault e
                cb model
          pure unit

onE :: EventType -> EventTarget -> (Event -> Effect Unit) -> Effect Unit
onE etype targ h = do
  listener <- eventListener h
  addEventListener etype listener false targ

traverseNodeList_
  :: forall m
   . MonadEffect m
  => (Element.Element -> m Unit)
  -> NodeList.NodeList
  -> m Unit
traverseNodeList_ f nl = do
  ns <- liftEffect $ NodeList.toArray nl
  for_ (Array.mapMaybe Element.fromNode ns) f
