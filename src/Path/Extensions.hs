module Path.Extensions (module Path.Extensions) where

import Control.Monad.Catch (MonadThrow)

import Path

dropExtension :: forall b. Path b File -> Path b File
dropExtension p =
  case splitExtension @Maybe p of
    Nothing -> p
    Just (p', _) -> p'
