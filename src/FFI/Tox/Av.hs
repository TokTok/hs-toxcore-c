{-# LANGUAGE CApiFFI #-}
-- | Raw bindings to @toxav.h@. "Network.Tox.C" is the safe API.
module FFI.Tox.Av where

import           Data.Int           (Int16, Int32)
import           Data.Word          (Word16, Word32, Word8)
import           FFI.Tox.Types      (AvAudioBitRateCb, AvAudioDataCb,
                                     AvAudioReceiveFrameCb, AvCallCb,
                                     AvCallStateCb, AvVideoBitRateCb,
                                     AvVideoReceiveFrameCb, CAvErrAnswer,
                                     CAvErrBitRateSet, CAvErrCall,
                                     CAvErrCallControl, CAvErrNew,
                                     CAvErrSendFrame, ToxAvPtr, ToxPtr)
import           Foreign.C.ConstPtr (ConstPtr (..))
import           Foreign.C.Types    (CBool (..), CChar (..), CInt (..),
                                     CSize (..))
import           Foreign.Ptr        (FunPtr, Ptr)

foreign import capi "tox/toxav.h toxav_group_send_audio" toxav_group_send_audio
    :: ToxPtr -> Word32 -> Ptr Int16 -> Word32 -> Word8 -> Word32 -> IO Int32
foreign import capi "tox/toxav.h toxav_groupchat_enable_av" toxav_groupchat_enable_av
    :: ToxPtr -> Word32 -> FunPtr AvAudioDataCb -> Ptr () -> IO Int32
foreign import capi "tox/toxav.h toxav_groupchat_disable_av" toxav_groupchat_disable_av
    :: ToxPtr -> Word32 -> IO Int32
foreign import capi "tox/toxav.h toxav_groupchat_av_enabled" toxav_groupchat_av_enabled
    :: ToxPtr -> Word32 -> IO CBool
foreign import capi "tox/toxav.h toxav_join_av_groupchat" toxav_join_av_groupchat
    :: ToxPtr
    -> Word32
    -> Ptr Word8
    -> Word16
    -> FunPtr AvAudioDataCb
    -> Ptr ()
    -> IO Int32
foreign import capi "tox/toxav.h toxav_add_av_groupchat" toxav_add_av_groupchat
    :: ToxPtr -> FunPtr AvAudioDataCb -> Ptr () -> IO Int32
foreign import capi "tox/toxav.h toxav_err_new_to_string" toxav_err_new_to_string
    :: CInt -> IO (ConstPtr CChar)
foreign import capi "tox/toxav.h toxav_new" toxav_new
    :: ToxPtr -> Ptr CAvErrNew -> IO ToxAvPtr
foreign import capi "tox/toxav.h toxav_kill" toxav_kill :: ToxAvPtr -> IO ()
foreign import capi "tox/toxav.h toxav_get_tox" toxav_get_tox
    :: ToxAvPtr -> IO ToxPtr
foreign import capi "tox/toxav.h toxav_iteration_interval" toxav_iteration_interval
    :: ToxAvPtr -> IO Word32
foreign import capi "tox/toxav.h toxav_iterate" toxav_iterate
    :: ToxAvPtr -> IO ()
foreign import capi "tox/toxav.h toxav_audio_iteration_interval" toxav_audio_iteration_interval
    :: ToxAvPtr -> IO Word32
foreign import capi "tox/toxav.h toxav_audio_iterate" toxav_audio_iterate
    :: ToxAvPtr -> IO ()
foreign import capi "tox/toxav.h toxav_video_iteration_interval" toxav_video_iteration_interval
    :: ToxAvPtr -> IO Word32
foreign import capi "tox/toxav.h toxav_video_iterate" toxav_video_iterate
    :: ToxAvPtr -> IO ()
foreign import capi "tox/toxav.h toxav_err_call_to_string" toxav_err_call_to_string
    :: CInt -> IO (ConstPtr CChar)
foreign import capi "tox/toxav.h toxav_call" toxav_call
    :: ToxAvPtr -> Word32 -> Word32 -> Word32 -> Ptr CAvErrCall -> IO CBool
foreign import capi "tox/toxav.h toxav_err_answer_to_string" toxav_err_answer_to_string
    :: CInt -> IO (ConstPtr CChar)
foreign import capi "tox/toxav.h toxav_answer" toxav_answer
    :: ToxAvPtr -> Word32 -> Word32 -> Word32 -> Ptr CAvErrAnswer -> IO CBool
foreign import capi "tox/toxav.h toxav_call_control_to_string" toxav_call_control_to_string
    :: CInt -> IO (ConstPtr CChar)
foreign import capi "tox/toxav.h toxav_err_call_control_to_string" toxav_err_call_control_to_string
    :: CInt -> IO (ConstPtr CChar)
foreign import capi "tox/toxav.h toxav_call_control" toxav_call_control
    :: ToxAvPtr -> Word32 -> CInt -> Ptr CAvErrCallControl -> IO CBool
foreign import capi "tox/toxav.h toxav_err_bit_rate_set_to_string" toxav_err_bit_rate_set_to_string
    :: CInt -> IO (ConstPtr CChar)
foreign import capi "tox/toxav.h toxav_err_send_frame_to_string" toxav_err_send_frame_to_string
    :: CInt -> IO (ConstPtr CChar)
foreign import capi "tox/toxav.h toxav_audio_send_frame" toxav_audio_send_frame
    :: ToxAvPtr
    -> Word32
    -> Ptr Int16
    -> CSize
    -> Word8
    -> Word32
    -> Ptr CAvErrSendFrame
    -> IO CBool
foreign import capi "tox/toxav.h toxav_audio_set_bit_rate" toxav_audio_set_bit_rate
    :: ToxAvPtr -> Word32 -> Word32 -> Ptr CAvErrBitRateSet -> IO CBool
foreign import capi "tox/toxav.h toxav_video_send_frame" toxav_video_send_frame
    :: ToxAvPtr
    -> Word32
    -> Word16
    -> Word16
    -> Ptr Word8
    -> Ptr Word8
    -> Ptr Word8
    -> Ptr CAvErrSendFrame
    -> IO CBool
foreign import capi "tox/toxav.h toxav_video_set_bit_rate" toxav_video_set_bit_rate
    :: ToxAvPtr -> Word32 -> Word32 -> Ptr CAvErrBitRateSet -> IO CBool
foreign import capi "tox/toxav.h toxav_callback_call" toxav_callback_call
    :: ToxAvPtr -> FunPtr AvCallCb -> Ptr () -> IO ()
foreign import capi "tox/toxav.h toxav_callback_call_state" toxav_callback_call_state
    :: ToxAvPtr -> FunPtr AvCallStateCb -> Ptr () -> IO ()
foreign import capi "tox/toxav.h toxav_callback_audio_bit_rate" toxav_callback_audio_bit_rate
    :: ToxAvPtr -> FunPtr AvAudioBitRateCb -> Ptr () -> IO ()
foreign import capi "tox/toxav.h toxav_callback_video_bit_rate" toxav_callback_video_bit_rate
    :: ToxAvPtr -> FunPtr AvVideoBitRateCb -> Ptr () -> IO ()
foreign import capi "tox/toxav.h toxav_callback_audio_receive_frame" toxav_callback_audio_receive_frame
    :: ToxAvPtr -> FunPtr AvAudioReceiveFrameCb -> Ptr () -> IO ()
foreign import capi "tox/toxav.h toxav_callback_video_receive_frame" toxav_callback_video_receive_frame
    :: ToxAvPtr -> FunPtr AvVideoReceiveFrameCb -> Ptr () -> IO ()
