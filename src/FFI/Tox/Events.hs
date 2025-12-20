{-# LANGUAGE CApiFFI #-}
-- | Raw bindings to @tox_events.h@. "Network.Tox.C" is the safe API.
module FFI.Tox.Events where

import           Data.Word          (Word32, Word8)
import           FFI.Tox.Types      (CErrEventsGetBytes, CErrEventsIterate,
                                     EventStruct, EventsPtr, IterateOptionsPtr,
                                     SystemPtr, ToxPtr)
import           Foreign.C.ConstPtr (ConstPtr (..))
import           Foreign.C.Types    (CBool (..), CChar (..), CInt (..))
import           Foreign.Ptr        (Ptr)

foreign import capi "tox/tox_events.h tox_events_get_size" tox_events_get_size
    :: EventsPtr -> IO Word32
foreign import capi "tox/tox_events.h tox_events_get" tox_events_get
    :: EventsPtr -> Word32 -> IO (ConstPtr EventStruct)
foreign import capi "tox/tox_events.h tox_events_iterate" tox_events_iterate
    :: ToxPtr -> IterateOptionsPtr -> Ptr CErrEventsIterate -> IO EventsPtr
foreign import capi "tox/tox_events.h tox_events_dispatch" tox_events_dispatch
    :: ToxPtr -> EventsPtr -> Ptr () -> IO ()
foreign import capi "tox/tox_events.h tox_events_free" tox_events_free
    :: EventsPtr -> IO ()
foreign import capi "tox/tox_events.h tox_events_bytes_size" tox_events_bytes_size
    :: EventsPtr -> IO Word32
foreign import capi "tox/tox_events.h tox_events_get_bytes" tox_events_get_bytes
    :: EventsPtr -> Ptr Word8 -> Word32 -> Ptr CErrEventsGetBytes -> IO CBool
foreign import capi "tox/tox_events.h tox_events_load" tox_events_load
    :: SystemPtr -> Ptr Word8 -> Word32 -> IO EventsPtr
foreign import capi "tox/tox_events.h tox_events_equal" tox_events_equal
    :: SystemPtr -> EventsPtr -> EventsPtr -> IO CBool
foreign import capi "tox/tox_events.h tox_events_init" tox_events_init
    :: ToxPtr -> IO ()
foreign import capi "tox/tox_events.h tox_err_events_iterate_to_string" tox_err_events_iterate_to_string
    :: CInt -> IO (ConstPtr CChar)
foreign import capi "tox/tox_events.h tox_err_events_get_bytes_to_string" tox_err_events_get_bytes_to_string
    :: CInt -> IO (ConstPtr CChar)
