module Store
  ( Store
  , newStore
  , read
  , write
  , subscribe
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (traverse_)
import Effect (Effect)
import Effect.Ref (Ref)
import Effect.Ref as Ref

newtype Store a = Store
  { value :: Ref a
  , listeners :: Ref (Array (a -> Effect Unit))
  }

newStore :: forall a. a -> Effect (Store a)
newStore initial = do
  value <- Ref.new initial
  listeners <- Ref.new []
  pure (Store { value, listeners })

read :: forall a. Store a -> Effect a
read (Store s) = Ref.read s.value

write :: forall a. Eq a => Store a -> a -> Effect Unit
write (Store s) next = do
  prev <- Ref.read s.value
  when (prev /= next) do
    Ref.write next s.value
    ls <- Ref.read s.listeners
    traverse_ (\cb -> cb next) ls

subscribe :: forall a. Store a -> (a -> Effect Unit) -> Effect Unit
subscribe (Store s) cb = do
  Ref.modify_ (\ls -> Array.snoc ls cb) s.listeners
  current <- Ref.read s.value
  cb current
