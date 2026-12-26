module Data.Tacview.Annotate (whileIO) where

import Control.Exception
import Control.Exception.Annotation

newtype While = While String

instance ExceptionAnnotation While where
    displayExceptionAnnotation (While s) = s

-- | Adds context to exceptions without changing their type, so callers can still catch, e.g., 'IOException'.
whileIO :: String -> IO a -> IO a
whileIO = annotateIO . While
