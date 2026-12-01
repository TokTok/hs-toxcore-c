{-# LANGUAGE CApiFFI #-}
-- | Raw bindings to @tox_options.h@. "Network.Tox.C" is the safe API.
module FFI.Tox.Options where

import           Data.Word          (Word16, Word8)
import           FFI.Tox.Types      (CErrOptionsNew, LogCb, OptionsPtr)
import           Foreign.C.ConstPtr (ConstPtr (..))
import           Foreign.C.String   (CString)
import           Foreign.C.Types    (CBool (..), CChar (..), CInt (..),
                                     CSize (..))
import           Foreign.Ptr        (FunPtr, Ptr)

foreign import capi "tox/tox_options.h tox_options_get_ipv6_enabled" tox_options_get_ipv6_enabled
    :: OptionsPtr -> IO CBool
foreign import capi "tox/tox_options.h tox_options_set_ipv6_enabled" tox_options_set_ipv6_enabled
    :: OptionsPtr -> CBool -> IO ()
foreign import capi "tox/tox_options.h tox_options_get_udp_enabled" tox_options_get_udp_enabled
    :: OptionsPtr -> IO CBool
foreign import capi "tox/tox_options.h tox_options_set_udp_enabled" tox_options_set_udp_enabled
    :: OptionsPtr -> CBool -> IO ()
foreign import capi "tox/tox_options.h tox_options_get_local_discovery_enabled" tox_options_get_local_discovery_enabled
    :: OptionsPtr -> IO CBool
foreign import capi "tox/tox_options.h tox_options_set_local_discovery_enabled" tox_options_set_local_discovery_enabled
    :: OptionsPtr -> CBool -> IO ()
foreign import capi "tox/tox_options.h tox_options_get_dht_announcements_enabled" tox_options_get_dht_announcements_enabled
    :: OptionsPtr -> IO CBool
foreign import capi "tox/tox_options.h tox_options_set_dht_announcements_enabled" tox_options_set_dht_announcements_enabled
    :: OptionsPtr -> CBool -> IO ()
foreign import capi "tox/tox_options.h tox_options_get_proxy_type" tox_options_get_proxy_type
    :: OptionsPtr -> IO CInt
foreign import capi "tox/tox_options.h tox_options_set_proxy_type" tox_options_set_proxy_type
    :: OptionsPtr -> CInt -> IO ()
foreign import capi "tox/tox_options.h tox_options_get_proxy_host" tox_options_get_proxy_host
    :: OptionsPtr -> IO (ConstPtr CChar)
foreign import capi "tox/tox_options.h tox_options_set_proxy_host" tox_options_set_proxy_host
    :: OptionsPtr -> CString -> IO CBool
foreign import capi "tox/tox_options.h tox_options_get_proxy_port" tox_options_get_proxy_port
    :: OptionsPtr -> IO Word16
foreign import capi "tox/tox_options.h tox_options_set_proxy_port" tox_options_set_proxy_port
    :: OptionsPtr -> Word16 -> IO ()
foreign import capi "tox/tox_options.h tox_options_get_start_port" tox_options_get_start_port
    :: OptionsPtr -> IO Word16
foreign import capi "tox/tox_options.h tox_options_set_start_port" tox_options_set_start_port
    :: OptionsPtr -> Word16 -> IO ()
foreign import capi "tox/tox_options.h tox_options_get_end_port" tox_options_get_end_port
    :: OptionsPtr -> IO Word16
foreign import capi "tox/tox_options.h tox_options_set_end_port" tox_options_set_end_port
    :: OptionsPtr -> Word16 -> IO ()
foreign import capi "tox/tox_options.h tox_options_get_tcp_port" tox_options_get_tcp_port
    :: OptionsPtr -> IO Word16
foreign import capi "tox/tox_options.h tox_options_set_tcp_port" tox_options_set_tcp_port
    :: OptionsPtr -> Word16 -> IO ()
foreign import capi "tox/tox_options.h tox_options_get_hole_punching_enabled" tox_options_get_hole_punching_enabled
    :: OptionsPtr -> IO CBool
foreign import capi "tox/tox_options.h tox_options_set_hole_punching_enabled" tox_options_set_hole_punching_enabled
    :: OptionsPtr -> CBool -> IO ()
foreign import capi "tox/tox_options.h tox_options_get_savedata_type" tox_options_get_savedata_type
    :: OptionsPtr -> IO CInt
foreign import capi "tox/tox_options.h tox_options_set_savedata_type" tox_options_set_savedata_type
    :: OptionsPtr -> CInt -> IO ()
foreign import capi "tox/tox_options.h tox_options_get_savedata_data" tox_options_get_savedata_data
    :: OptionsPtr -> IO (ConstPtr Word8)
foreign import capi "tox/tox_options.h tox_options_set_savedata_data" tox_options_set_savedata_data
    :: OptionsPtr -> Ptr Word8 -> CSize -> IO CBool
foreign import capi "tox/tox_options.h tox_options_get_savedata_length" tox_options_get_savedata_length
    :: OptionsPtr -> IO CSize
foreign import capi "tox/tox_options.h tox_options_set_savedata_length" tox_options_set_savedata_length
    :: OptionsPtr -> CSize -> IO ()
foreign import capi "tox/tox_options.h tox_options_get_log_callback" tox_options_get_log_callback
    :: OptionsPtr -> IO (FunPtr LogCb)
foreign import capi "tox/tox_options.h tox_options_set_log_callback" tox_options_set_log_callback
    :: OptionsPtr -> FunPtr LogCb -> IO ()
foreign import capi "tox/tox_options.h tox_options_get_log_user_data" tox_options_get_log_user_data
    :: OptionsPtr -> IO (Ptr ())
foreign import capi "tox/tox_options.h tox_options_set_log_user_data" tox_options_set_log_user_data
    :: OptionsPtr -> Ptr () -> IO ()
foreign import capi "tox/tox_options.h tox_options_get_experimental_owned_data" tox_options_get_experimental_owned_data
    :: OptionsPtr -> IO CBool
foreign import capi "tox/tox_options.h tox_options_set_experimental_owned_data" tox_options_set_experimental_owned_data
    :: OptionsPtr -> CBool -> IO ()
foreign import capi "tox/tox_options.h tox_options_get_experimental_thread_safety" tox_options_get_experimental_thread_safety
    :: OptionsPtr -> IO CBool
foreign import capi "tox/tox_options.h tox_options_set_experimental_thread_safety" tox_options_set_experimental_thread_safety
    :: OptionsPtr -> CBool -> IO ()
foreign import capi "tox/tox_options.h tox_options_get_experimental_groups_persistence" tox_options_get_experimental_groups_persistence
    :: OptionsPtr -> IO CBool
foreign import capi "tox/tox_options.h tox_options_set_experimental_groups_persistence" tox_options_set_experimental_groups_persistence
    :: OptionsPtr -> CBool -> IO ()
foreign import capi "tox/tox_options.h tox_options_get_experimental_disable_dns" tox_options_get_experimental_disable_dns
    :: OptionsPtr -> IO CBool
foreign import capi "tox/tox_options.h tox_options_set_experimental_disable_dns" tox_options_set_experimental_disable_dns
    :: OptionsPtr -> CBool -> IO ()
foreign import capi "tox/tox_options.h tox_options_default" tox_options_default
    :: OptionsPtr -> IO ()
foreign import capi "tox/tox_options.h tox_options_copy" tox_options_copy
    :: OptionsPtr -> OptionsPtr -> IO ()
foreign import capi "tox/tox_options.h tox_options_new" tox_options_new
    :: Ptr CErrOptionsNew -> IO OptionsPtr
foreign import capi "tox/tox_options.h tox_options_free" tox_options_free
    :: OptionsPtr -> IO ()
foreign import capi "tox/tox_options.h tox_proxy_type_to_string" tox_proxy_type_to_string
    :: CInt -> IO (ConstPtr CChar)
foreign import capi "tox/tox_options.h tox_savedata_type_to_string" tox_savedata_type_to_string
    :: CInt -> IO (ConstPtr CChar)
foreign import capi "tox/tox_options.h tox_err_options_new_to_string" tox_err_options_new_to_string
    :: CInt -> IO (ConstPtr CChar)
