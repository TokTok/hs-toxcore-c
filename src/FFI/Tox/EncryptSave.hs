{-# LANGUAGE CApiFFI #-}
-- | Raw bindings to @toxencryptsave.h@. "Network.Tox.C" is the safe API.
module FFI.Tox.EncryptSave where

import           Data.Word          (Word32, Word8)
import           FFI.Tox.Types      (CErrDecryption, CErrEncryption,
                                     CErrGetSalt, CErrKeyDerivation, PassKeyPtr)
import           Foreign.C.ConstPtr (ConstPtr (..))
import           Foreign.C.Types    (CBool (..), CChar (..), CInt (..),
                                     CSize (..))
import           Foreign.Ptr        (FunPtr, Ptr)

foreign import capi "tox/toxencryptsave.h tox_pass_salt_length" tox_pass_salt_length
    :: Word32
foreign import capi "tox/toxencryptsave.h tox_pass_key_length" tox_pass_key_length
    :: Word32
foreign import capi "tox/toxencryptsave.h tox_pass_encryption_extra_length" tox_pass_encryption_extra_length
    :: Word32
foreign import capi "tox/toxencryptsave.h tox_err_key_derivation_to_string" tox_err_key_derivation_to_string
    :: CInt -> IO (ConstPtr CChar)
foreign import capi "tox/toxencryptsave.h tox_err_encryption_to_string" tox_err_encryption_to_string
    :: CInt -> IO (ConstPtr CChar)
foreign import capi "tox/toxencryptsave.h tox_err_decryption_to_string" tox_err_decryption_to_string
    :: CInt -> IO (ConstPtr CChar)
foreign import capi "tox/toxencryptsave.h tox_pass_encrypt" tox_pass_encrypt
    :: Ptr Word8
    -> CSize
    -> Ptr Word8
    -> CSize
    -> Ptr Word8
    -> Ptr CErrEncryption
    -> IO CBool
foreign import capi "tox/toxencryptsave.h tox_pass_decrypt" tox_pass_decrypt
    :: Ptr Word8
    -> CSize
    -> Ptr Word8
    -> CSize
    -> Ptr Word8
    -> Ptr CErrDecryption
    -> IO CBool
foreign import capi "tox/toxencryptsave.h tox_pass_key_free" tox_pass_key_free
    :: PassKeyPtr -> IO ()
foreign import capi "tox/toxencryptsave.h tox_pass_key_derive" tox_pass_key_derive
    :: Ptr Word8 -> CSize -> Ptr CErrKeyDerivation -> IO PassKeyPtr
foreign import capi "tox/toxencryptsave.h tox_pass_key_derive_with_salt" tox_pass_key_derive_with_salt
    :: Ptr Word8 -> CSize -> Ptr Word8 -> Ptr CErrKeyDerivation -> IO PassKeyPtr
foreign import capi "tox/toxencryptsave.h tox_pass_key_encrypt" tox_pass_key_encrypt
    :: PassKeyPtr
    -> Ptr Word8
    -> CSize
    -> Ptr Word8
    -> Ptr CErrEncryption
    -> IO CBool
foreign import capi "tox/toxencryptsave.h tox_pass_key_decrypt" tox_pass_key_decrypt
    :: PassKeyPtr
    -> Ptr Word8
    -> CSize
    -> Ptr Word8
    -> Ptr CErrDecryption
    -> IO CBool
foreign import capi "tox/toxencryptsave.h tox_err_get_salt_to_string" tox_err_get_salt_to_string
    :: CInt -> IO (ConstPtr CChar)
foreign import capi "tox/toxencryptsave.h tox_get_salt" tox_get_salt
    :: Ptr Word8 -> Ptr Word8 -> Ptr CErrGetSalt -> IO CBool
foreign import capi "tox/toxencryptsave.h tox_is_data_encrypted" tox_is_data_encrypted
    :: Ptr Word8 -> IO CBool
foreign import capi "tox/toxencryptsave.h &tox_pass_key_free" p_tox_pass_key_free
    :: FunPtr (PassKeyPtr -> IO ())
