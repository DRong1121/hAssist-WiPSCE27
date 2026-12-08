module ListT (ListT, toList) where

import Control.Monad (ap, MonadPlus)
import Control.Monad.Trans -- .Class (MonadTrans(..))
import Control.Applicative (Alternative(..))

newtype ListT m a = ListT { next :: m (Maybe (a, ListT m a)) }

toList :: Monad m => ListT m a -> m [a]
toList (ListT m) = do
  step <- m
  case step of
    Nothing     -> return []
    Just (a, t) -> fmap (a:) (toList t)

instance Monad m => Functor (ListT m) where
  fmap f (ListT m) = ListT $ do
    step <- m
    case step of
      Nothing     -> return Nothing
      Just (a, t) -> return (Just (f a, fmap f t))

instance Monad m => Applicative (ListT m) where
  pure a = ListT $ return (Just (a, empty))
  (<*>)  = ap

instance Monad m => Monad (ListT m) where
  return = pure
  ListT m >>= f = ListT $ do
    step <- m
    case step of
      Nothing     -> return Nothing
      Just (a, t) -> next (f a <|> (t >>= f))

instance MonadTrans ListT where
  lift m = ListT $ fmap (\a -> Just (a, empty)) m

instance Monad m => Alternative (ListT m) where
  empty                = ListT (return Nothing)
  ListT m1 <|> t2 = ListT $ do
    step <- m1
    case step of
      Nothing      -> next t2
      Just (a, t1) -> return (Just (a, t1 <|> t2))

instance Monad m => MonadPlus (ListT m)
