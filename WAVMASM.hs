{-# LANGUAGE LambdaCase #-}

module WAVMASM where

import Control.Monad.State as ST
import Data.ByteString.Builder (word8, int32LE, word32LE, Builder, hPutBuilder)
import Data.Function ((&))
import Data.Int (Int32)
import Data.Maybe (fromJust)
import Data.Word (Word8, Word32)
import System.IO

type WAVMBool   = Word8
type WAVMInt    = Int32
type WAVMOffset = Word32

true :: WAVMBool
false :: WAVMBool
true  = 1
false = 0

data WAVMInstr
  = Push
  | Ldi WAVMInt
  | Ldb WAVMBool
  | Acc WAVMOffset
  | Clos WAVMOffset
  | Let | EndLet
  | B WAVMOffset
  | Bf WAVMOffset
  | Add | Sub | Le | Eq
  | App | TApp | Mark
  | Grab | Ret
  | Dum WAVMOffset | Upd WAVMOffset
  | Halt
  | BfLabel String
  | ClosLabel String
  | Label String WAVMInstr
  deriving (Eq, Show)

type Code = [WAVMInstr]

assoc :: (Eq k, Num v) => k -> (Maybe v -> v) -> [(k, v)] -> [(k, v)]
assoc k f [] = [(k, f Nothing)]
assoc k f (kv@(k', v'):kvs)
  | k == k'   = (k, f (Just v')):kvs
  | otherwise = kv : assoc k f kvs

backpatch :: Code -> Code
backpatch is = let table = ST.execState (stat 0 is) [] in elim table is
  where 
    stat :: WAVMOffset -> Code -> ST.State [(String, WAVMOffset)] ()
    stat o is = case is of
      Label lab instr : is' -> do modify ((lab, o):); stat (o + sizeof instr) is'
      i:is'                 -> stat (o + sizeof i) is'
      []                    -> return ()
    elim :: [(String, WAVMOffset)] -> Code -> Code
    elim table = fmap $ \case
      BfLabel lab   -> Bf (lookup lab table & fromJust)
      ClosLabel lab -> Clos (lookup lab table & fromJust)
      Label lab i   -> i
      i             -> i
    sizeof :: WAVMInstr -> WAVMOffset
    sizeof (Ldi _)       = 5
    sizeof (Ldb _)       = 2
    sizeof (Acc _)       = 5
    sizeof (Clos _)      = 5
    sizeof (B _)         = 5
    sizeof (Bf _)        = 5
    sizeof (Dum _)       = 5
    sizeof (Upd _)       = 5
    sizeof (BfLabel _)   = 5
    sizeof (ClosLabel _) = 5
    sizeof (Label _ _ )  = error "Unexpected label in sizeof"
    sizeof _             = 1

encodeWAVM :: Code -> Builder
encodeWAVM = foldr (\i bs -> toByteString i <> bs) mempty
  where toByteString :: WAVMInstr -> Builder
        toByteString = \case
          Push   -> word8 0
          Ldi n  -> word8 1 <> int32LE n
          Ldb b  -> word8 2 <> word8 b
          Acc o  -> word8 3 <> word32LE o
          Clos o -> word8 4 <> word32LE o
          Let    -> word8 5
          EndLet -> word8 6
          B o    -> word8 7 <> word32LE o
          Bf o   -> word8 8 <> word32LE o
          Add    -> word8 9
          Sub    -> word8 10
          Le     -> word8 11
          Eq     -> word8 12
          App    -> word8 13
          TApp   -> word8 14
          Mark   -> word8 15
          Grab   -> word8 16
          Ret    -> word8 17
          Dum o  -> word8 18 <> word32LE o
          Upd o  -> word8 19 <> word32LE o
          Halt   -> word8 20
          Label _ _ -> error "Unexpected label"

assemblyWAVM :: System.IO.FilePath -> Code -> System.IO.IO ()
assemblyWAVM path code =
  let code' = backpatch code 
  in System.IO.withFile path System.IO.WriteMode (`hPutBuilder` encodeWAVM code')

ex0 :: Code
ex0 = [ Ldi 2
      , Push
      , Ldi 1
      , Add
      , Halt ]

ex1 :: Code
ex1 = [ Mark
      , Ldi 10
      , Push
      , ClosLabel "foo"
      , App
      , Halt
      , Label "foo" (Acc 0)
      , Ret
      ]

ex2 :: Code
ex2 = [ Mark
      , Ldi 3
      , Push
      , ClosLabel "foo"
      , App
      , Let
      , Mark
      , Ldi 2
      , Push
      , Acc 0
      , App
      , EndLet
      , Halt
      , Label "foo" Grab
      , Acc 0
      , Push
      , Acc 1
      , Add
      , Ret
      ]

exSum :: Code
exSum = [ Dum 1
        , ClosLabel "sum"
        , Upd 0
        , Mark
        , Ldi 0  , Push
        , Ldi 10 , Push
        , Acc 0
        , App
        , EndLet
        , Halt
        , Label "sum" Grab
        , Ldi 0, Push
        , Acc 1
        , Eq
        , BfLabel "L00"
        , Acc 0
        , Ret
        , Label "L00" (Acc 0) , Push
        , Acc 1
        , Add , Push
        , Ldi 1 , Push
        , Acc 1
        , Sub , Push
        , Acc 2
        , TApp
        ]

exTarai :: Code
exTarai = [ Dum 1
          , ClosLabel "tarai"
          , Upd 0
          , Mark
          , Ldi 0  , Push
          , Ldi 7  , Push
          , Ldi 13 , Push
          , Acc 0
          , App
          , EndLet
          , Halt
          , Label "tarai" Grab
          , Grab
          , Acc 1 , Push
          , Acc 2
          , Le
          , BfLabel "L00"
          , Acc 1
          , Ret
          , Label "L00" Mark
          
          , Acc 1 , Push
          , Acc 2 , Push
          , Ldi 1 , Push
          , Acc 0
          , Sub , Push
          , Acc 3
          , App , Push

          , Mark
          , Acc 2 , Push
          , Acc 0 , Push
          , Ldi 1 , Push
          , Acc 1
          , Sub , Push
          , Acc 3
          , App , Push

          , Mark
          , Acc 0 , Push
          , Acc 1 , Push
          , Ldi 1 , Push
          , Acc 2
          , Sub , Push
          , Acc 3
          , App , Push

          , Acc 3
          , TApp
          ]

exFib :: Code
exFib = [ Dum 1
        , ClosLabel "fib"
        , Upd 0
        , Mark
        , Ldi 30 , Push
        , Acc 0
        , App
        , EndLet
        , Halt
        
        , Label "fib" (Ldi 1)
        , Push
        , Acc 0
        , Le
        , BfLabel "L00"
        , Ldi 1
        , Ret
        , Label "L00" Mark
        , Ldi 1 , Push
        , Acc 0
        , Sub , Push
        , Acc 1
        , App , Push

        , Mark
        , Ldi 2 , Push
        , Acc 0
        , Sub , Push
        , Acc 1
        , App
        
        , Add
        , Ret
        ]

exEven :: Code
exEven = [ Dum 2
         , ClosLabel "odd"
         , Upd 0
         , ClosLabel "even"
         , Upd 1
         , Mark
         , Ldi 21 , Push
         , Acc 1
         , App
         , EndLet , EndLet
         , Halt

         , Label "even" (Ldi 0)
         , Push
         , Acc 0
         , Eq
         , BfLabel "L00"
         , Ldb true
         , Ret
         , Label "L00" (Ldi 1)
         , Push
         , Acc 0
         , Sub , Push
         , Acc 1
         , TApp

         , Label "odd" (Ldi 0)
         , Push
         , Acc 0
         , Eq
         , BfLabel "L01"
         , Ldb false
         , Ret
         , Label "L01" (Ldi 1)
         , Push
         , Acc 0
         , Sub , Push
         , Acc 2
         , TApp
         ]

main :: IO ()
main = do
  assemblyWAVM "example-1-sum.wavm" exSum
  assemblyWAVM "example-2-tarai.wavm" exTarai
  assemblyWAVM "example-3-fib.wavm" exFib
  assemblyWAVM "example-4-even.wavm" exEven
