{-# LANGUAGE CApiFFI #-}
-- | Raw bindings to @tox_log_level.h@. "Network.Tox.C" is the safe API.
module FFI.Tox.LogLevel where

import           Foreign.C.ConstPtr (ConstPtr (..))
import           Foreign.C.Types    (CChar (..), CInt (..))

foreign import capi "tox/tox_log_level.h tox_log_level_to_string" tox_log_level_to_string
    :: CInt -> IO (ConstPtr CChar)
