-- | The bytecode file: a program written as bytes, read back by hand, and verified before the
-- machine runs it.
--
-- Layout (integers big-endian): the magic @GLADOS@, a version byte, then the source name, the
-- constants, the global names and the functions. A string is its UTF-8 length on 4 bytes and
-- its bytes. 'decode' accepts exactly what 'encode' writes; 'verify' then checks every index
-- an instruction holds, so that a damaged file is refused instead of crashing the machine.
module Glados.Bytecode.Encoding
  ( encode,
    decode,
    verify,
    formatVersion,
  )
where

import Control.Monad (replicateM, unless, when)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Reader (ReaderT, ask, runReaderT)
import Control.Monad.Trans.State.Strict (StateT, evalStateT, get, put)
import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import Data.ByteString qualified as B
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy qualified as BL
import Data.Char (chr, ord)
import Data.List qualified as List
import Data.Word (Word32, Word8)
import GHC.Float (castDoubleToWord64, castWord64ToDouble)
import Glados.Bytecode.Instruction
import Glados.Lang.Position (Pos (..))

magic :: B.ByteString
magic = B.pack (map (fromIntegral . ord) "GLADOS")

formatVersion :: Word8
formatVersion = 1

encode :: Program -> B.ByteString
encode program =
  BL.toStrict . Builder.toLazyByteString $
    Builder.byteString magic
      <> Builder.word8 formatVersion
      <> string (programSource program)
      <> list constant (programConstants program)
      <> list string (programNames program)
      <> list function (programFunctions program)

list :: (a -> Builder.Builder) -> [a] -> Builder.Builder
list item xs = count (length xs) <> foldMap item xs

count :: Int -> Builder.Builder
count = Builder.word32BE . fromIntegral

string :: String -> Builder.Builder
string s = let bytes = BL.toStrict (Builder.toLazyByteString (Builder.stringUtf8 s)) in count (B.length bytes) <> Builder.byteString bytes

constant :: Constant -> Builder.Builder
constant c = case c of
  CInt n -> Builder.word8 0 <> Builder.word8 (if n < 0 then 1 else 0) <> bytesOf (magnitude (abs n))
  CFloat d -> Builder.word8 1 <> Builder.word64BE (castDoubleToWord64 d)
  CStr s -> Builder.word8 2 <> string s
  where
    bytesOf bs = count (length bs) <> foldMap Builder.word8 bs
    magnitude 0 = []
    magnitude n = magnitude (n `shiftR` 8) <> [fromInteger (n .&. 0xFF)]

function :: Function -> Builder.Builder
function f =
  string (functionName f)
    <> count (functionParams f)
    <> list string (functionLocals f)
    <> list string (functionCaptures f)
    <> list instruction (functionCode f)
    <> list (\(Pos line column) -> count line <> count column) (functionPositions f)

instruction :: Instr -> Builder.Builder
instruction instr = case instr of
  PushConst i -> op 0 <> count i
  PushNone -> op 1
  PushBool b -> op 2 <> Builder.word8 (if b then 1 else 0)
  LoadLocal i -> op 3 <> count i
  StoreLocal i -> op 4 <> count i
  LoadCapture i -> op 5 <> count i
  LoadSelf -> op 6
  LoadGlobal i -> op 7 <> count i
  StoreGlobal i -> op 8 <> count i
  MakeClosure f sources -> op 9 <> count f <> list source sources
  MakeList n -> op 10 <> count n
  Call n -> op 11 <> count n
  TailCall n -> op 12 <> count n
  Return -> op 13
  Jump a -> op 14 <> count a
  JumpIfFalse c a -> op 15 <> enum c <> count a
  JumpIfTrue c a -> op 16 <> enum c <> count a
  CheckBool c -> op 17 <> enum c
  Unary u -> op 18 <> enum u
  Binary b -> op 19 <> enum b
  Index -> op 20
  Slice lower upper -> op 21 <> Builder.word8 ((if lower then 1 else 0) .|. (if upper then 2 else 0))
  SetIndex -> op 22
  Elements -> op 23
  ForNext l c a -> op 24 <> count l <> count c <> count a
  Pop -> op 25
  where
    op = Builder.word8
    enum :: (Enum e) => e -> Builder.Builder
    enum = Builder.word8 . fromIntegral . fromEnum
    source s = case s of
      FromLocal i -> Builder.word8 0 <> count i
      FromCapture i -> Builder.word8 1 <> count i
      FromSelf -> Builder.word8 2

-- | Reading bytes: the input, the offset, and the first error met.
type Decoder = ReaderT B.ByteString (StateT Int (Either String))

failure :: String -> Decoder a
failure = lift . lift . Left

byte :: Decoder Word8
byte = do
  bytes <- ask
  offset <- lift get
  case B.indexMaybe bytes offset of
    Just b -> lift (put (offset + 1)) >> pure b
    Nothing -> failure "the file ends too early"

word32 :: Decoder Word32
word32 = do
  bs <- replicateM 4 byte
  pure (List.foldl' (\acc b -> acc `shiftL` 8 .|. fromIntegral b) 0 bs)

natural :: Decoder Int
natural = fromIntegral <$> word32

-- | A number of items: each takes a byte at least, so a damaged size larger than what is
-- left of the file is refused before anything is allocated for it.
size :: Decoder Int
size = do
  n <- natural
  remaining <- (\bytes offset -> B.length bytes - offset) <$> ask <*> lift get
  if n > remaining then failure "a size is larger than the file" else pure n

many :: Decoder a -> Decoder [a]
many item = size >>= (`replicateM` item)

bytesN :: Int -> Decoder B.ByteString
bytesN n = do
  bytes <- ask
  offset <- lift get
  when (offset + n > B.length bytes) (failure "the file ends too early")
  lift (put (offset + n))
  pure (B.take n (B.drop offset bytes))

utf8String :: Decoder String
utf8String = size >>= bytesN >>= either failure pure . decodeUtf8 . B.unpack

-- | UTF-8 decoding by hand: shortest forms only, no surrogates, nothing above U+10FFFF.
decodeUtf8 :: [Word8] -> Either String String
decodeUtf8 bytes = case bytes of
  [] -> Right []
  b : rest
    | b < 0x80 -> (chr (fromIntegral b) :) <$> decodeUtf8 rest
    | b .&. 0xE0 == 0xC0 -> continuation 1 (fromIntegral b .&. 0x1F) 0x80 rest
    | b .&. 0xF0 == 0xE0 -> continuation 2 (fromIntegral b .&. 0x0F) 0x800 rest
    | b .&. 0xF8 == 0xF0 -> continuation 3 (fromIntegral b .&. 0x07) 0x10000 rest
    | otherwise -> invalid
  where
    invalid = Left "a string is not valid UTF-8"
    continuation :: Int -> Int -> Int -> [Word8] -> Either String String
    continuation n lead least rest =
      let (tailBytes, more) = splitAt n rest
       in if length tailBytes /= n || any (\t -> t .&. 0xC0 /= 0x80) tailBytes
            then invalid
            else
              let code = List.foldl' (\acc t -> acc `shiftL` 6 .|. (fromIntegral t .&. 0x3F)) lead tailBytes
               in if code < least || code > 0x10FFFF || (code >= 0xD800 && code <= 0xDFFF)
                    then invalid
                    else (chr code :) <$> decodeUtf8 more

decode :: B.ByteString -> Either String Program
decode bytes = evalStateT (runReaderT program bytes) 0
  where
    program = do
      header <- bytesN (B.length magic)
      unless (header == magic) (failure "not a GLaDOS bytecode file")
      version <- byte
      unless (version == formatVersion) (failure ("bytecode format " <> show version <> " is not supported (this machine reads format " <> show formatVersion <> ")"))
      p <- Program <$> utf8String <*> many decodeConstant <*> many utf8String <*> many decodeFunction
      end <- lift get
      unless (end == B.length bytes) (failure "unexpected bytes after the program")
      pure p

decodeConstant :: Decoder Constant
decodeConstant =
  byte >>= \case
    0 -> do
      sign <- byte
      magnitude <- many byte
      let n = List.foldl' (\acc b -> acc * 256 + toInteger b) 0 magnitude
      case sign of
        0 -> pure (CInt n)
        1 -> pure (CInt (negate n))
        _ -> failure "a bad integer sign"
    1 -> do
      bs <- replicateM 8 byte
      pure (CFloat (castWord64ToDouble (List.foldl' (\acc b -> acc `shiftL` 8 .|. fromIntegral b) 0 bs)))
    2 -> CStr <$> utf8String
    tag -> failure ("an unknown constant tag " <> show tag)

decodeFunction :: Decoder Function
decodeFunction = do
  name <- utf8String
  params <- natural
  locals <- many utf8String
  captures <- many utf8String
  code <- many decodeInstruction
  positions <- many (Pos <$> natural <*> natural)
  pure (Function name params locals captures code positions)

decodeInstruction :: Decoder Instr
decodeInstruction =
  byte >>= \case
    0 -> PushConst <$> natural
    1 -> pure PushNone
    2 ->
      byte >>= \case
        0 -> pure (PushBool False)
        1 -> pure (PushBool True)
        _ -> failure "a bad boolean"
    3 -> LoadLocal <$> natural
    4 -> StoreLocal <$> natural
    5 -> LoadCapture <$> natural
    6 -> pure LoadSelf
    7 -> LoadGlobal <$> natural
    8 -> StoreGlobal <$> natural
    9 -> MakeClosure <$> natural <*> many captureSource
    10 -> MakeList <$> natural
    11 -> Call <$> natural
    12 -> TailCall <$> natural
    13 -> pure Return
    14 -> Jump <$> natural
    15 -> JumpIfFalse <$> enumByte <*> natural
    16 -> JumpIfTrue <$> enumByte <*> natural
    17 -> CheckBool <$> enumByte
    18 -> Unary <$> enumByte
    19 -> Binary <$> enumByte
    20 -> pure Index
    21 -> byte >>= \flags -> if flags > 3 then failure "bad slice flags" else pure (Slice (flags .&. 1 /= 0) (flags .&. 2 /= 0))
    22 -> pure SetIndex
    23 -> pure Elements
    24 -> ForNext <$> natural <*> natural <*> natural
    25 -> pure Pop
    other -> failure ("an unknown instruction " <> show other)
  where
    captureSource =
      byte >>= \case
        0 -> FromLocal <$> natural
        1 -> FromCapture <$> natural
        2 -> pure FromSelf
        _ -> failure "a bad capture"

-- | A byte naming one of the constructors of an enumeration.
enumByte :: forall e. (Enum e, Bounded e) => Decoder e
enumByte = do
  b <- fromIntegral <$> byte
  if b <= fromEnum (maxBound :: e) then pure (toEnum b) else failure "a value out of range"

-- | Every index in range, every function ending its code with a return, every closure
-- capturing what its function expects. The machine checks again as it runs.
verify :: Program -> Either String Program
verify program = do
  case programFunctions program of
    top : _ | functionParams top == 0 -> pure ()
    _ -> Left "the program has no top level"
  mapM_ function' (zip [0 :: Int ..] (programFunctions program))
  pure program
  where
    functions = programFunctions program
    function' (index, f) = do
      let codeLength = length (functionCode f)
          locals = length (functionLocals f)
          context message = Left ("function " <> show index <> " (" <> functionName f <> "): " <> message)
      when (functionParams f > locals) (context "more parameters than local slots")
      when (length (functionPositions f) /= codeLength) (context "positions do not match the code")
      case reverse (functionCode f) of
        lastInstr : _ | lastInstr == Return || isTailCall lastInstr -> pure ()
        _ -> context "the code does not end with a return"
      mapM_ (either context pure . check codeLength locals (length (functionCaptures f))) (functionCode f)
    isTailCall i = case i of
      TailCall _ -> True
      _ -> False
    check codeLength locals captures instr = case instr of
      PushConst i -> within "constant" i (length (programConstants program))
      LoadLocal i -> within "local slot" i locals
      StoreLocal i -> within "local slot" i locals
      LoadCapture i -> within "captured value" i captures
      LoadGlobal i -> within "global name" i (length (programNames program))
      StoreGlobal i -> within "global name" i (length (programNames program))
      MakeClosure f sources -> do
        within "function" f (length functions)
        let expected = maybe 0 (length . functionCaptures) (lookupIndex functions f)
        when (f == 0) (Left "the top level cannot be a closure")
        when (length sources /= expected) (Left "a closure does not capture what its function expects")
        mapM_ (source locals captures) sources
      Jump a -> within "jump target" a codeLength
      JumpIfFalse _ a -> within "jump target" a codeLength
      JumpIfTrue _ a -> within "jump target" a codeLength
      ForNext l c a -> within "local slot" l locals >> within "local slot" c locals >> within "jump target" a codeLength
      _ -> Right ()
    source locals captures s = case s of
      FromLocal i -> within "local slot" i locals
      FromCapture i -> within "captured value" i captures
      FromSelf -> Right ()
    within what i limit = unless (i >= 0 && i < limit) (Left ("no " <> what <> " " <> show i))
    lookupIndex xs i = case drop i xs of
      x : _ | i >= 0 -> Just x
      _ -> Nothing
