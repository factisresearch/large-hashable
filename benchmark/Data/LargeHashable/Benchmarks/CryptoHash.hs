{-# LANGUAGE MagicHash #-}
module Data.LargeHashable.Benchmarks.CryptoHash where

-- keep imports in alphabetic order (in Emacs, use "M-x sort-lines")
import Data.Bits
import Data.List (foldl')
import Data.Word
import qualified Crypto.Hash.MD5 as MD5
import qualified Crypto.Hash.SHA256 as SHA256
import qualified Crypto.Hash.SHA512 as SHA512
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base16 as Base16
import qualified Data.ByteString.Builder as B
import qualified Data.ByteString.Char8 as BSC
import qualified Data.ByteString.Lazy as BSL
import qualified Data.Text as T
import qualified Data.Text.Encoding as T

data HashAlgorithm
    = MD5
    | SHA256
    | SHA512
      deriving (Eq, Show)

data HashCtx
    = MD5Ctx !MD5.Ctx
    | SHA256Ctx !SHA256.Ctx
    | SHA512Ctx !SHA512.Ctx

newtype Hash = Hash { unHash :: BS.ByteString }
    deriving (Eq)

instance Show Hash where
    show (Hash bs) =
        BSC.unpack (Base16.encode bs)

hashMd5 :: LargeHashable h => h -> Hash
hashMd5 h =
    let ctx = hashInit MD5
    in hashFinish (hashUpdate ctx h)

hashInit :: HashAlgorithm -> HashCtx
hashInit alg =
    case alg of
      MD5 -> MD5Ctx MD5.init
      SHA256 -> SHA256Ctx SHA256.init
      SHA512 -> SHA512Ctx SHA512.init

hashFinish :: HashCtx -> Hash
hashFinish ctx =
    Hash $ case ctx of
      MD5Ctx c -> MD5.finalize c
      SHA256Ctx c -> SHA256.finalize c
      SHA512Ctx c -> SHA512.finalize c

updateCtx :: HashCtx -> BS.ByteString -> HashCtx
updateCtx ctx bs =
    case ctx of
      MD5Ctx c -> MD5Ctx (MD5.update c bs)
      SHA256Ctx c -> SHA256Ctx (SHA256.update c bs)
      SHA512Ctx c -> SHA512Ctx (SHA512.update c bs)

updateFromBuilder :: HashCtx -> B.Builder -> HashCtx
updateFromBuilder ctx builder =
    foldl' updateCtx ctx (BSL.toChunks (B.toLazyByteString builder))

class LargeHashable a where
    hashUpdate :: HashCtx -> a -> HashCtx

instance LargeHashable BS.ByteString where
    hashUpdate = updateCtx

instance LargeHashable Int where
    hashUpdate ctx i =
        -- we can make this faster by accessing the machine represenation of an int
        let w = (fromIntegral (toInteger i)) :: Word64
        in updateCtx ctx (BS.pack [(fromIntegral (shiftR w 56) :: Word8)
                                  ,(fromIntegral (shiftR w 48) :: Word8)
                                  ,(fromIntegral (shiftR w 40) :: Word8)
                                  ,(fromIntegral (shiftR w 32) :: Word8)
                                  ,(fromIntegral (shiftR w 24) :: Word8)
                                  ,(fromIntegral (shiftR w 16) :: Word8)
                                  ,(fromIntegral (shiftR w  8) :: Word8)
                                  ,(fromIntegral (w)           :: Word8)])

instance LargeHashable T.Text where
    hashUpdate ctx t = updateCtx ctx (T.encodeUtf8 t)

instance LargeHashable a => LargeHashable [a] where
    hashUpdate ctx l =
        foldl' hashUpdate ctx l
