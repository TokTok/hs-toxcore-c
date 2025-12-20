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

-- | Calls a C function with an error out-parameter, which C sets to 0 on
-- success. Each function's points to its own error enum, which C keeps as an
-- int.
callErrFun :: CEnum err => (Ptr e -> IO r) -> IO (Either err r)
callErrFun f = alloca $ \errPtr -> do
    poke errPtr (0 :: CInt)
    result <- f (castPtr errPtr)
    err <- peek errPtr
    return $ if err == 0 then Right result else Left (fromCEnum err)

-- | 'callErrFun' for a function whose result only says whether it worked.
callErrFun_ :: CEnum err => (Ptr e -> IO r) -> IO (Either err ())
callErrFun_ f = fmap (() <$) (callErrFun f)

-- | A C value the bindings don't know, from a toxcore other than the one they
-- were generated for.
unknownCEnum :: String -> CInt -> a
unknownCEnum name value = error $ "unknown " <> name <> " value " <> show value
