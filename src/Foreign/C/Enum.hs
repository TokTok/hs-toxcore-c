-- | C enums as Haskell sum types, marshalled by their real C values.
module Foreign.C.Enum
    ( CEnum (..)
    , callErrFun
    , callErrFun_
    , unknownCEnum
    ) where

import           Foreign.C.Types       (CInt)
import           Foreign.Marshal.Alloc (alloca)
import           Foreign.Ptr           (Ptr, castPtr)
import           Foreign.Storable      (peek, poke)

-- | A Haskell type for a C enum. Error enums leave out their OK value.
class CEnum a where
    toCEnum   :: a -> CInt
    fromCEnum :: CInt -> a

-- | Call a C function with an error out-parameter. C writes 0 on success or an
-- integer error enum value on failure.
callErrFun :: CEnum err => (Ptr e -> IO r) -> IO (Either err r)
callErrFun f = alloca $ \errPtr -> do
    poke errPtr (0 :: CInt)
    result <- f (castPtr errPtr)
    err <- peek errPtr
    return $ if err == 0 then Right result else Left (fromCEnum err)

-- | 'callErrFun' for a function whose result only says whether it worked.
callErrFun_ :: CEnum err => (Ptr e -> IO r) -> IO (Either err ())
callErrFun_ f = fmap (() <$) (callErrFun f)

-- | Raise an error for an unrecognised C enum value from a different toxcore
-- version.
unknownCEnum :: String -> CInt -> a
unknownCEnum name value = error $ "unknown " <> name <> " value " <> show value
