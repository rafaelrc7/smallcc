module Assembly.ABI
  ( aggregatePassing, ArgumentLocation (..), planArguments, returnRegisters,
    copyBytes, packBytes, unpackBytes,
  ) where

import           Assembly.IR
import           Language.C.Layout
import           Language.C.Type   (CType (..), TypeSize (..))

-- Only integer/pointer and double leaves are present in the supported C subset.
aggregatePassing :: TypeTable -> CType -> AggregatePassing
aggregatePassing table typ = case typeSize table typ of
  Just (TypeSize bytes) | bytes <= 16 -> InRegisters
    [if any (\(offset, size, cls) -> cls == IntegerClass && offset < end && offset + size > start) leaves
      then IntegerClass else SSEClass
    | start <- [0, 8 .. bytes - 1], let end = start + 8]
  _ -> InMemory
  where
    leaves = flatten 0 typ
    flatten offset (ArrayType element count) =
      concat [flatten (offset + index * bytesOf element) element | index <- [0 .. count - 1]]
    flatten offset aggregate@AggregateType {} = case lookupAggregate table aggregate of
      Just layout -> concat [flatten (offset + memberOffset member) (memberType member) | member <- aggregateMembers layout]
      Nothing -> []
    flatten offset scalar = [(offset, bytesOf scalar, case scalar of FloatingType {} -> SSEClass; _ -> IntegerClass)]
    bytesOf value = maybe 0 typeSizeBytes (typeSize table value)

data ArgumentLocation
  = RegisterArgument [(Int, Either GPRegister XMMRegister)]
  | StackArgument Int
  deriving (Show)

-- Roll back the entire register assignment if any part of an aggregate spills.
planArguments :: Bool -> [ObjectType] -> ([ArgumentLocation], Int)
planArguments hidden = go (if hidden then drop 1 integerRegisters else integerRegisters) floatingRegisters 0
  where
    integerRegisters = [DI, SI, DX, CX, R8, R9]
    floatingRegisters = [XMM0 .. XMM7]
    go _ _ bytes [] = ([], bytes)
    go integers floating bytes (typ:rest) =
      let classes = case typ of
            FloatingObject {}                       -> Just [SSEClass]
            AggregateObject _ _ InMemory            -> Nothing
            AggregateObject _ _ (InRegisters parts) -> Just parts
            _                                       -> Just [IntegerClass]
          assign i f [] = Just (i, f, [])
          assign (r:rs) f (IntegerClass:cs) = do
            (i', f', parts) <- assign rs f cs
            pure (i', f', Left r : parts)
          assign i (r:rs) (SSEClass:cs) = do
            (i', f', parts) <- assign i rs cs
            pure (i', f', Right r : parts)
          assign _ _ _ = Nothing
      in case classes >>= assign integers floating of
        Just (i', f', registers) ->
          let (locations, total) = go i' f' bytes rest
          in (RegisterArgument (zip [0,8..] registers) : locations, total)
        Nothing ->
          let size = roundUp 8 (objectTypeSize typ)
              (locations, total) = go integers floating (bytes + size) rest
          in (StackArgument bytes : locations, total)

returnRegisters :: [EightbyteClass] -> [(Int, Either GPRegister XMMRegister)]
returnRegisters = go 0 [AX, DX] [XMM0, XMM1]
  where
    go _ _ _ [] = []
    go offset (r:rs) floating (IntegerClass:rest) = (offset, Left r) : go (offset + 8) rs floating rest
    go offset integers (r:rs) (SSEClass:rest) = (offset, Right r) : go (offset + 8) integers rs rest
    go _ _ _ _ = error "unsupported aggregate return convention"

copyBytes :: Int -> MemoryOperand -> MemoryOperand -> [Instruction]
copyBytes count source destination
  | count <= 0 = []
  | otherwise = Mov (IntegerFormat width) (Memory source) (Memory destination)
      : copyBytes (count - bytes) (Displaced source bytes) (Displaced destination bytes)
  where
    (width, bytes) | count >= 8 = (Quadword, 8)
                   | count >= 4 = (Longword, 4)
                   | otherwise = (Byte, 1)

packBytes :: Int -> MemoryOperand -> GPRegister -> [Instruction]
packBytes count source register = Mov (IntegerFormat Quadword) (Imm 0) (Reg register) :
  concat [ [Binary (IntegerFormat Quadword) LogicalShiftLeft (Imm 8) (Reg register) | index < count - 1]
    <> [Mov (IntegerFormat Byte) (Memory (Displaced source index)) (Reg register)]
    | index <- reverse [0 .. count - 1]]

unpackBytes :: Int -> GPRegister -> MemoryOperand -> [Instruction]
unpackBytes count register destination = concat
  [[Mov (IntegerFormat Byte) (Reg register) (Memory (Displaced destination index))]
    <> [Binary (IntegerFormat Quadword) LogicalShiftRight (Imm 8) (Reg register) | index < count - 1]
  | index <- [0 .. count - 1]]
