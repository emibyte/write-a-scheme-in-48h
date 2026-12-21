{-# LANGUAGE ExistentialQuantification #-}

module Main (main) where

import Control.Monad (liftM, void)
import Control.Monad.Except
import Control.Monad.IO.Class
import Data.Array
import Data.Complex
import Data.IORef
import Data.List (unsnoc)
import Data.Ratio
import Numeric
import System.Environment
import System.IO
import Text.ParserCombinators.Parsec hiding (spaces)

-- Chapter: building a REPL
flushStr :: String -> IO ()
flushStr str = putStr str >> hFlush stdout

readPrompt :: String -> IO String
readPrompt prompt = flushStr prompt >> getLine

evalString :: Env -> String -> IO String
evalString env expr = runIOThrows $ liftM show $ (liftThrows $ readExpr expr) >>= eval env

evalAndPrint :: Env -> String -> IO ()
evalAndPrint env expr = evalString env expr >>= putStrLn

until_ :: (Monad m) => (a -> Bool) -> m a -> (a -> m ()) -> m ()
until_ predicate prompt action = do
  result <- prompt
  if predicate result
    then return ()
    else action result >> until_ predicate prompt action

primitiveBindings :: IO Env
primitiveBindings =
  nullEnv
    >>= ( flip bindVars $
            map (makeFunction PrimitiveFunc) primitives
              ++ map (makeFunction IOFunc) ioPrimitives
        )
  where
    makeFunction constructor (var, func) = (var, constructor func)

runOne :: [String] -> IO ()
runOne args = do
  env <- primitiveBindings >>= flip bindVars [("args", List $ map String $ drop 1 args)]
  (runIOThrows $ liftM show $ eval env (List [Atom "load", String (args !! 0)]))
    >>= hPutStrLn stderr

-- runOne expr = primitiveBindings >>= flip evalAndPrint expr

runRepl :: IO ()
runRepl = primitiveBindings >>= until_ (== "quit") (readPrompt "LISP>>> ") . evalAndPrint

-- Variable and assignments
type Env = IORef [(String, IORef LispVal)]

nullEnv :: IO Env
nullEnv = newIORef []

type IOThrowsError = ExceptT LispError IO

liftThrows :: ThrowsError a -> IOThrowsError a
liftThrows (Left err) = throwError err
liftThrows (Right val) = return val

runIOThrows :: IOThrowsError String -> IO String
runIOThrows action = runExceptT (trapError action) >>= return . extractValue

isBound :: Env -> String -> IO Bool
isBound envRef var = readIORef envRef >>= return . maybe False (const True) . lookup var

getVar :: Env -> String -> IOThrowsError LispVal
getVar envRef var = do
  env <- liftIO $ readIORef envRef
  maybe
    (throwError $ UnboundVar "Getting an unbound variable" var)
    (liftIO . readIORef)
    (lookup var env)

setVar :: Env -> String -> LispVal -> IOThrowsError LispVal
setVar envRef var val = do
  env <- liftIO $ readIORef envRef
  maybe
    (throwError $ UnboundVar "Setting an unbound variable" var)
    (liftIO . (flip writeIORef val))
    (lookup var env)
  return val

defineVar :: Env -> String -> LispVal -> IOThrowsError LispVal
defineVar envRef var val = do
  alreadyDefined <- liftIO $ isBound envRef var
  if alreadyDefined
    then setVar envRef var val >>= return
    else liftIO $ do
      valRef <- newIORef val
      env <- readIORef envRef
      writeIORef envRef ((var, valRef) : env)
      return val

bindVars :: Env -> [(String, LispVal)] -> IO Env
bindVars envRef bindings = readIORef envRef >>= extendEnv >>= newIORef
  where
    extendEnv env = liftM (++ env) (mapM addBinding bindings)
    addBinding (var, value) = do
      ref <- newIORef value
      return (var, ref)

-- TODO(emi): implementing number tower
--            we need an integer type
--            and then a number type which can be either complex c real c rational c integer

data LispVal
  = Atom String
  | List [LispVal]
  | DottedList [LispVal] LispVal
  | Vector (Array Int LispVal)
  | Number Integer
  | Float Double
  | Rational Rational
  | Complex (Complex Double)
  | String String
  | Character Char
  | Bool Bool
  | PrimitiveFunc ([LispVal] -> ThrowsError LispVal)
  | Func
      { funcParams :: [String],
        funcVararg :: (Maybe String),
        funcBody :: [LispVal],
        funcClosure :: Env
      }
  | IOFunc ([LispVal] -> IOThrowsError LispVal)
  | Port Handle

main :: IO ()
main = do
  args <- getArgs
  if null args then runRepl else runOne args

symbol :: Parser Char
symbol = oneOf "!$%&|*+-/:<=>?@^_~"

spaces :: Parser ()
spaces = skipMany1 (void space <|> comment)

-- NOTE(emi): comment is a ; followed by anything until a newline character
--            needs to be () so it can be used with my spaces
--            (integrating it into spaces was the way i figured i could get comments)
comment :: Parser ()
comment = char ';' >> manyTill anyChar newline >> return ()

readOrThrow :: Parser a -> String -> ThrowsError a
readOrThrow parser input = case parse parser "lisp" input of
  Left err -> throwError $ Parser err
  Right val -> return val

readExpr :: String -> ThrowsError LispVal
readExpr = readOrThrow parseExpr

readExprList :: String -> ThrowsError [LispVal]
readExprList = readOrThrow (endBy parseExpr spaces)

escapedChars :: Parser Char
escapedChars = do
  _ <- char '\\'
  x <- oneOf "\\\"nrt"
  return $ case x of
    '\\' -> x
    '"' -> x
    'n' -> '\n'
    'r' -> '\r'
    't' -> '\t'
    _ -> x -- NOTE(emi): unreachable given oneOf

parseString :: Parser LispVal
parseString = do
  _ <- char '"'
  x <- many $ escapedChars <|> noneOf "\"\\"
  _ <- char '"'
  return $ String x

parseBool :: Parser LispVal
parseBool = do
  _ <- char '#'
  (char 't' >> return (Bool True)) <|> (char 'f' >> return (Bool False))

parseAtom :: Parser LispVal
parseAtom = do
  first <- letter <|> symbol
  rest <- many (letter <|> digit <|> symbol)
  let atom = first : rest
  return $ case atom of
    "#t" -> Bool True -- TODO(emi): can't happen anymore
    "#f" -> Bool False -- TODO(emi): can't happen anymore
    _ -> Atom atom

-- TODO(emi): WE CANT PARSE -x as a negative numebr yet btw LOL
-- parseNumber :: Parser LispVal
-- parseNumber = liftM (Number . read) $ many1 digit
parseNumber :: Parser LispVal
parseNumber = parseDecimal <|> parseDecimalWithTag <|> parseBinary <|> parseOctal <|> parseHexadecimal

parseDecimal :: Parser LispVal
parseDecimal = parseNumber'

parseDecimalWithTag :: Parser LispVal
parseDecimalWithTag = try $ char '#' >> char 'd' >> parseDecimal

parseBinary :: Parser LispVal
parseBinary = do
  _ <- try $ string "#b"
  x <- many1 $ oneOf "10"
  return $ Number (bin2dig x)

bin2dig :: [Char] -> Integer
bin2dig =
  let digitToInt x = if x == '0' then 0 else 1
   in foldl' (\acc x -> acc * 2 + digitToInt x) 0

parseOctal :: Parser LispVal
parseOctal = do
  _ <- try $ string "#o"
  x <- many1 octDigit
  return $ Number (oct2dig x)

oct2dig :: [Char] -> Integer
oct2dig x = fst (readOct x !! 0)

parseHexadecimal :: Parser LispVal
parseHexadecimal = do
  _ <- try $ string "#x"
  x <- many1 hexDigit
  return $ Number (hex2dig x)

hex2dig :: [Char] -> Integer
hex2dig x = fst (readHex x !! 0)

parseCharacter :: Parser LispVal
parseCharacter = do
  _ <- try $ string "#\\"
  value <- try (string "newline" <|> string "space") <|> do x <- anyChar; notFollowedBy alphaNum; return [x]
  return $ case value of
    "space" -> Character ' '
    "newline" -> Character '\n'
    _ -> Character (value !! 0)

-- exercise 1.1
parseNumber' :: Parser LispVal
parseNumber' = do
  digits <- many1 digit
  (return . Number . read) digits

-- exercise 1.2
_parseNumber'' :: Parser LispVal
_parseNumber'' = many1 digit >>= return . Number . read

-- TODO(emi): #e and #i for exactness
parseFloat :: Parser LispVal
parseFloat = do
  first <- many1 digit
  _ <- char '.'
  after <- many1 digit
  let (parsed, _) = (readFloat $ first ++ "." ++ after) !! 0
  return $ Float parsed

parseRational :: Parser LispVal
parseRational = do
  numeratorDigits <- many1 digit
  _ <- char '/'
  denominatorDigits <- many1 digit
  return $ Rational $ (read numeratorDigits) % (read denominatorDigits)

parseComplex :: Parser LispVal
parseComplex = do
  real <- (try parseFloat <|> parseDecimal)
  _ <- char '+'
  imaginary <- (try parseFloat <|> parseDecimal)
  _ <- char 'i'
  case (toDouble real, toDouble imaginary) of
    (Just x, Just y) -> return $ Complex (x :+ y)
    -- NOTE(emi): this cant actually happen so i guess this is fine for now?
    _ -> fail "parseComplex: expected numeric real/imaginary parts"

-- TODO(emi): there should be a better way of doing this?
toDouble :: LispVal -> Maybe Double
toDouble (Float f) = Just f
toDouble (Number n) = Just $ fromIntegral n
toDouble _ = Nothing

parseAnyList :: Parser LispVal
parseAnyList = do
  _ <- char '('
  first <- sepEndBy parseExpr spaces
  maybeSecond <- optionMaybe (char '.' >> spaces >> parseExpr)
  _ <- char ')'
  return $ case maybeSecond of
    Just second -> DottedList first second
    Nothing -> List first

_parseList :: Parser LispVal
_parseList = liftM List $ sepBy parseExpr spaces

_parseDottedList :: Parser LispVal
_parseDottedList = do
  headList <- endBy parseExpr spaces
  tailList <- char '.' >> spaces >> parseExpr
  return $ DottedList headList tailList

parseQuoted :: Parser LispVal
parseQuoted = do
  _ <- char '\''
  x <- parseExpr
  return $ List [Atom "quote", x]

parseQuasiquoted :: Parser LispVal
parseQuasiquoted = do
  _ <- char '`'
  x <- parseExpr
  return $ List [Atom "quasiquote", x]

parseUnquote :: Parser LispVal
parseUnquote = do
  _ <- char ','
  x <- parseExpr
  return $ List [Atom "unquote", x]

parseUnquoteSplicing :: Parser LispVal
parseUnquoteSplicing = do
  _ <- string ",@"
  x <- parseExpr
  return $ List [Atom "unquote-splicing", x]

parseVector :: Parser LispVal
parseVector = do
  values <- sepBy parseExpr spaces
  return $ Vector $ listArray (0, length values - 1) values

-- TODO(emi): group the numerical stuff into a separate function so it doesnt clog this one so much
parseExpr :: Parser LispVal
parseExpr =
  parseAtom
    <|> parseString
    <|> try parseComplex
    <|> try parseFloat
    <|> try parseRational
    <|> try parseNumber
    <|> try parseBool
    <|> try parseCharacter
    <|> parseQuasiquoted
    <|> parseUnquoteSplicing
    <|> parseUnquote
    <|> parseQuoted
    <|> parseAnyList
    <|> do
      _ <- char '#'
      _ <- char '('
      x <- try parseVector
      _ <- char ')'
      return x

-- Evaluation Part 1 Chapter:
showVal :: LispVal -> String
showVal (String contents) = "\"" ++ contents ++ "\""
showVal (Atom name) = name
showVal (Number contents) = show contents
showVal (Float contents) = show contents
showVal (Rational contents) = show contents
showVal (Complex contents) = show contents
showVal (Bool True) = "#t"
showVal (Bool False) = "#f"
showVal (Character content) = show content
showVal (List contents) = "(" ++ unwordsList contents ++ ")"
showVal (DottedList head_ tail_) = "(" ++ unwordsList head_ ++ " . " ++ showVal tail_ ++ ")"
showVal (Vector arr) = show arr
showVal (PrimitiveFunc _) = "<primitive>"
showVal (Func {funcParams = args, funcVararg = varargs, funcBody = _, funcClosure = _}) =
  "(lambda ("
    ++ unwords (map show args)
    ++ ( case varargs of
           Nothing -> ""
           Just arg -> " . " ++ arg
       )
    ++ ")  ...)"
showVal (IOFunc _) = "<IO primitive>"
showVal (Port _) = "<IO port>"

unwordsList :: [LispVal] -> String
unwordsList = unwords . map showVal

instance Show LispVal where show = showVal

eval :: Env -> LispVal -> IOThrowsError LispVal
eval _ val@(String _) = return val
eval _ val@(Number _) = return val
eval _ val@(Float _) = return val
eval _ val@(Rational _) = return val
eval _ val@(Complex _) = return val
eval _ val@(Bool _) = return val
eval _ val@(Character _) = return val
eval env (Atom var) = getVar env var
eval _ (List [Atom "quote", val]) = return val -- NOTE(emi): quote -> dont eval
eval env (List [Atom "if", pred_, conseq, alt]) =
  do
    result <- eval env pred_
    case result of
      Bool False -> eval env alt
      _ -> eval env conseq
eval env (List [Atom "load", String filename]) = load filename >>= liftM last . mapM (eval env)
eval env (List [Atom "set!", Atom var, form]) = eval env form >>= setVar env var
eval env (List [Atom "define", Atom var, form]) = eval env form >>= defineVar env var
eval env (List (Atom "define" : List (Atom var : params) : body)) =
  makeNormalFunc env params body >>= defineVar env var
eval env (List (Atom "define" : DottedList (Atom var : params) varargs : body)) =
  makeVarArgs varargs env params body >>= defineVar env var
eval env (List (Atom "lambda" : List params : body)) =
  makeNormalFunc env params body
eval env (List (Atom "lambda" : DottedList params varargs : body)) =
  makeVarArgs varargs env params body
eval env (List (Atom "lambda" : varargs@(Atom _) : body)) =
  makeVarArgs varargs env [] body
-- (cond ((> 3 2) 'greater)
--       ((< 3 2) 'lesser)
--       (else 'equal))
eval env (List ((Atom "cond") : clauses)) = evalCond env clauses
eval env (List ((Atom "case") : key : clauses)) = eval env key >>= evalCase env clauses
eval env (List (func : args)) = do
  fun <- eval env func
  argVals <- mapM (eval env) args
  apply fun argVals
eval _ _ = throwError $ Default "not implemented yet"

-- TODO(emi): evalCase and evalCond got a lil bit whackier after introducing environments and iothrows
--            need to think about whether theres a better way of doing this

-- clause => ((<datum1> ...) <expression1> <expression2> ...),
-- where each <datum> is an external representation of some object.
-- All the <datum>s must be distinct. The last <clause> may be an ``else clause,'' which has the form
evalCase :: Env -> [LispVal] -> LispVal -> IOThrowsError LispVal
evalCase _ [] key = throwError $ BadSpecialForm "no clause matched for key" key
evalCase env (form@(List (Atom "else" : exprs)) : []) _ = mapM (eval env) exprs >>= liftThrows . getCaseExpr form
evalCase _ (form@(List (Atom "else" : _)) : _) _ =
  throwError $ BadSpecialForm "malformed case clause: non final else clause" form
evalCase env (form@(List ((List datums) : exprs)) : clauses) key = do
  matches <- findMatchingDatum datums
  if matches then mapM (eval env) exprs >>= liftThrows . getCaseExpr form else evalCase env clauses key
  where
    findMatchingDatum (datum : rest) = case eqv [key, datum] of
      Right (Bool True) -> return True
      _ -> findMatchingDatum rest
    findMatchingDatum [] = return False
evalCase _ (badStuff : _) _ = throwError $ BadSpecialForm "malformed case clause" badStuff

getCaseExpr :: LispVal -> [LispVal] -> ThrowsError LispVal
getCaseExpr form exprs = case unsnoc exprs of
  Just (_, lastElement) -> return lastElement
  Nothing -> throwError $ BadSpecialForm "no value found in exprs that matched key" form

-- NOTE(emi): according to R5RS spec (:nerd_emoji:) we kinda have to consider here that val can be a
--            list of values in which case what should actually be returned from a case is the last value in
--            that list. we do that in `getConseqVal`
evalCond :: Env -> [LispVal] -> IOThrowsError LispVal
evalCond _ [] = throwError $ BadSpecialForm "no clause matched" (List [])
evalCond env (List (Atom "else" : conseqs) : []) = mapM (eval env) conseqs >>= liftThrows . getConseqVal (Atom "else")
evalCond _ (form@(List (Atom "else" : _)) : _) =
  throwError $ BadSpecialForm "malformed cond clause: non final else clause" form
evalCond env (List (cond : conseqs) : xs) = do
  evaledCond <- eval env cond
  case evaledCond of
    Bool True -> mapM (eval env) conseqs >>= liftThrows . getConseqVal cond
    _ -> evalCond env xs
evalCond _ (badStuff : _) = throwError $ BadSpecialForm "malformed clause in cond" badStuff

getConseqVal :: LispVal -> [LispVal] -> ThrowsError LispVal
getConseqVal cond xs = case unsnoc xs of
  Just (_, lastElement) -> return lastElement
  Nothing -> throwError $ BadSpecialForm "no value found in cond clause" (List (cond : []))

apply :: LispVal -> [LispVal] -> IOThrowsError LispVal
apply (PrimitiveFunc fun) args = liftThrows $ fun args
apply (Func params varargs body closure) args =
  if num params /= num args && varargs == Nothing
    then throwError $ NumArgs (num params) args
    else (liftIO $ bindVars closure $ zip params args) >>= bindVarArgs varargs >>= evalBody
  where
    remainingArgs = drop (length params) args
    num = toInteger . length
    evalBody env = liftM last $ mapM (eval env) body
    bindVarArgs arg env = case arg of
      Just argName -> liftIO $ bindVars env [(argName, List $ remainingArgs)]
      Nothing -> return env
apply (IOFunc fun) args = fun args
apply notFunc _ = throwError $ NotFunction "can't apply to something that is not a function" (showVal notFunc)

ioPrimitives :: [(String, [LispVal] -> IOThrowsError LispVal)]
ioPrimitives =
  [ ("apply", applyProc),
    ("open-input-file", makePort ReadMode),
    ("open-output-file", makePort WriteMode),
    ("close-input-port", closePort),
    ("close-output-port", closePort),
    ("read", readProc),
    ("write", writeProc),
    ("read-contents", readContents),
    ("read-all", readAll)
  ]

applyProc :: [LispVal] -> IOThrowsError LispVal
applyProc [fun, List args] = apply fun args
applyProc (fun : args) = apply fun args
applyProc empty@[] = throwError $ BadSpecialForm "no function or args given" (List empty)

makePort :: IOMode -> [LispVal] -> IOThrowsError LispVal
makePort mode [String filename] = liftM Port $ liftIO $ openFile filename mode
makePort mode args = throwError $ NumArgs 2 ((String $ show mode) : args)

closePort :: [LispVal] -> IOThrowsError LispVal
closePort [Port port] = liftIO $ hClose port >> (return $ Bool True)
closePort badArgs = throwError $ NumArgs 1 badArgs

readProc :: [LispVal] -> IOThrowsError LispVal
readProc [] = readProc [Port stdin]
readProc [Port port] = (liftIO $ hGetLine port) >>= liftThrows . readExpr
readProc badArgs = throwError $ NumArgs 1 badArgs

writeProc :: [LispVal] -> IOThrowsError LispVal
writeProc [obj] = writeProc [obj, Port stdout]
writeProc [obj, Port port] = liftIO $ hPrint port obj >> (return $ Bool True)
writeProc [_, badType] = throwError $ TypeMismatch "Port" badType
writeProc badArgs = throwError $ NumArgs 2 badArgs

readContents :: [LispVal] -> IOThrowsError LispVal
readContents [String filename] = liftM String $ liftIO $ readFile filename
readContents [badType] = throwError $ TypeMismatch "String" badType
readContents badArgs = throwError $ NumArgs 1 badArgs

load :: String -> IOThrowsError [LispVal]
load filename = (liftIO $ readFile filename) >>= liftThrows . readExprList

readAll :: [LispVal] -> IOThrowsError LispVal
readAll [String filename] = liftM List $ load filename
readAll [badType] = throwError $ TypeMismatch "String" badType
readAll badArgs = throwError $ NumArgs 1 badArgs

primitives :: [(String, [LispVal] -> ThrowsError LispVal)]
primitives =
  [ ("+", numericBinop (+)),
    ("-", numericBinop (-)),
    ("*", numericBinop (*)),
    ("/", numericBinop div),
    ("mod", numericBinop mod),
    ("quotient", numericBinop quot),
    ("remainder", numericBinop rem),
    ("string?", unaryOp stringp),
    ("symbol?", unaryOp symbolp),
    ("number?", unaryOp numberp),
    ("complex?", unaryOp complexp),
    ("real?", unaryOp realp),
    ("rational?", unaryOp rationalp),
    ("integer?", unaryOp integerp),
    -- ("exact?", _),     -- TODO(emi): havent implemented exactness
    -- ("inexact?", _),   -- TODO(emi): havent implemented exactness
    ("boolean?", unaryOp booleanp),
    ("pair?", unaryOp pairp), -- TODO(emi): is this correct? i think so tbh, but its also still kinda buggy mmh
    ("list?", unaryOp listp),
    -- ("procedure?", _), -- TODO(emi): we do not have procedures yet
    ("vector?", unaryOp vectorp),
    ("string->symbol", unaryOp stringToSymbol),
    ("symbol->string", unaryOp symbolToString),
    ("=", numBoolBinop (==)),
    ("<", numBoolBinop (<)),
    (">", numBoolBinop (>)),
    ("/=", numBoolBinop (/=)),
    (">=", numBoolBinop (>=)),
    ("<=", numBoolBinop (<=)),
    ("&&", boolBoolBinop (&&)),
    ("||", boolBoolBinop (||)),
    ("string=?", strBoolBinop (==)),
    ("string<?", strBoolBinop (<)),
    ("string>?", strBoolBinop (>)),
    ("string<=?", strBoolBinop (<=)),
    ("string>=?", strBoolBinop (>=)),
    ("string-length", stringLength),
    ("string-ref", stringRef),
    ("make-string", makeString),
    -- ("string-set", _)
    ("car", car),
    ("cdr", cdr),
    ("cons", cons),
    ("eq?", eqv),
    ("eqv?", eqv),
    ("equal?", equal)
  ]

makeFunc :: Maybe String -> Env -> [LispVal] -> [LispVal] -> IOThrowsError LispVal
makeFunc varargs env params body = return $ Func (map showVal params) varargs body env

makeNormalFunc :: Env -> [LispVal] -> [LispVal] -> IOThrowsError LispVal
makeNormalFunc = makeFunc Nothing

makeVarArgs :: LispVal -> Env -> [LispVal] -> [LispVal] -> IOThrowsError LispVal
makeVarArgs = makeFunc . Just . showVal

-- TODO(emi): this needs to work on the whole num stack!!! not just integers
numericBinop :: (Integer -> Integer -> Integer) -> [LispVal] -> ThrowsError LispVal
-- numericBinop op params = Number $ foldl1 op $ map unpackNum params
numericBinop _ [] = throwError $ NumArgs 2 []
numericBinop _ singleVal@[_] = throwError $ NumArgs 2 singleVal
numericBinop op params = mapM unpackNum params >>= return . Number . foldl1 op

-- NOTE(emi): kinda whacky but since we defined primitives with [LispVal] -> LispVal we kinda have to do it like this
unaryOp :: (LispVal -> LispVal) -> [LispVal] -> ThrowsError LispVal
unaryOp op [param] = return $ op param
unaryOp op (param : _) = return $ op param
unaryOp _ [] = throwError $ NumArgs 1 []

boolBinop :: (LispVal -> ThrowsError a) -> (a -> a -> Bool) -> [LispVal] -> ThrowsError LispVal
boolBinop unpacker op params =
  if length params /= 2
    then throwError $ NumArgs 2 params
    else do
      left <- unpacker $ params !! 0
      right <- unpacker $ params !! 1
      return $ Bool $ left `op` right

numBoolBinop :: (Integer -> Integer -> Bool) -> [LispVal] -> ThrowsError LispVal
numBoolBinop = boolBinop unpackNum

boolBoolBinop :: (Bool -> Bool -> Bool) -> [LispVal] -> ThrowsError LispVal
boolBoolBinop = boolBinop unpackBool

strBoolBinop :: (String -> String -> Bool) -> [LispVal] -> ThrowsError LispVal
strBoolBinop = boolBinop unpackString

stringp :: LispVal -> LispVal
stringp (String _) = Bool True
stringp _ = Bool False

symbolp :: LispVal -> LispVal
symbolp (Atom _) = Bool True
symbolp _ = Bool False

booleanp :: LispVal -> LispVal
booleanp (Bool _) = Bool True
booleanp _ = Bool False

vectorp :: LispVal -> LispVal
vectorp (Vector _) = Bool True
vectorp _ = Bool False

listp :: LispVal -> LispVal
listp (List _) = Bool True
listp (DottedList _ _) = Bool True
listp _ = Bool False

numberp :: LispVal -> LispVal
numberp (Number _) = Bool True
numberp (Complex _) = Bool True
numberp (Float _) = Bool True
numberp (Rational _) = Bool True
numberp _ = Bool False

complexp :: LispVal -> LispVal
complexp (Complex _) = Bool True
complexp _ = Bool False

realp :: LispVal -> LispVal
realp (Float _) = Bool True
realp _ = Bool False

rationalp :: LispVal -> LispVal
rationalp (Rational _) = Bool True
rationalp _ = Bool False

integerp :: LispVal -> LispVal
integerp (Number _) = Bool True
integerp _ = Bool False

pairp :: LispVal -> LispVal
pairp (List (_ : _)) = Bool True
pairp (List []) = Bool False
pairp (DottedList _ _) = Bool True
pairp _ = Bool False

-- TODO(emi): this needs to unpack all number types in the future!
unpackNum :: LispVal -> ThrowsError Integer
unpackNum (Number n) = return n
unpackNum notNum = throwError $ TypeMismatch "number" notNum

unpackBool :: LispVal -> ThrowsError Bool
unpackBool (Bool b) = return b
unpackBool notBool = throwError $ TypeMismatch "boolean" notBool

unpackString :: LispVal -> ThrowsError String
unpackString (String s) = return s
unpackString (Number n) = return $ show n
unpackString (Bool b) = return $ show b
unpackString notString = throwError $ TypeMismatch "string" notString

-- NOTE(emi): cool language extension thingy allows this
data Unpacker = forall a. (Eq a) => AnyUnpacker (LispVal -> ThrowsError a)

unpackEquals :: LispVal -> LispVal -> Unpacker -> ThrowsError Bool
unpackEquals arg1 arg2 (AnyUnpacker unpacker) =
  ( do
      unpacked1 <- unpacker arg1
      unpacked2 <- unpacker arg2
      return $ unpacked1 == unpacked2
  )
    `catchError` (const $ return False)

-- unpackNum (String s) =
--   let parsed = reads s :: [(Integer, String)]
--    in if null parsed
--         then 0
--         else fst $ parsed !! 0
-- unpackNum (List [n]) = unpackNum n
-- unpackNum _ = 0

-- TODO(emi): what do when non good input?
symbolToString :: LispVal -> LispVal
symbolToString (Atom name) = String name
symbolToString _ = String ""

stringToSymbol :: LispVal -> LispVal
stringToSymbol (String s) = Atom s
stringToSymbol _ = Atom ""

-- List Primitives
car :: [LispVal] -> ThrowsError LispVal
car [List (x : _)] = return x
car [DottedList (x : _) _] = return x
car [badArg] = throwError $ TypeMismatch "pair" badArg
car badArgList = throwError $ NumArgs 1 badArgList

cdr :: [LispVal] -> ThrowsError LispVal
cdr [List (_ : xs)] = return $ List xs
cdr [DottedList [_] x] = return x
cdr [DottedList (_ : xs) x] = return $ DottedList xs x
cdr [badArg] = throwError $ TypeMismatch "pair" badArg
cdr badArgList = throwError $ NumArgs 1 badArgList

cons :: [LispVal] -> ThrowsError LispVal
cons [x1, List []] = return $ List [x1]
cons [x, List xs] = return $ List $ x : xs
cons [x, DottedList xs xlast] = return $ DottedList (x : xs) xlast
cons [x1, x2] = return $ DottedList [x1] x2
cons badArgList = throwError $ NumArgs 2 badArgList

-- String Primitives
stringLength :: [LispVal] -> ThrowsError LispVal
stringLength [String s] = return $ Number $ fromIntegral $ length s
stringLength [notString] = throwError $ TypeMismatch "String" notString
stringLength badArgsList = throwError $ NumArgs 1 badArgsList

stringRef :: [LispVal] -> ThrowsError LispVal
stringRef [String s, Number i] =
  let len = fromIntegral $ length s
      idx = fromIntegral i
   in if i >= 0 && i < len
        then return $ Character $ s !! idx
        else throwError $ Default "index out range"
stringRef args@[_, _] = throwError $ TypeMismatch "String and Number" (List args)
stringRef badArgsList = throwError $ NumArgs 2 badArgsList

makeString :: [LispVal] -> ThrowsError LispVal
-- NOTE(emi): no idea what to use here but since the spec says its undefined anyway null character should indicate garbage fine enough i guess?
makeString [Number k] = return $ String $ replicate (fromIntegral k) '\0'
makeString [Number k, Character c] = return $ String $ replicate (fromIntegral k) c
makeString [notNumber] = throwError $ TypeMismatch "Number" notNumber
makeString args@[_, _] = throwError $ TypeMismatch "Number and Character" (List args)
-- NOTE(emi): technically could be 1 or 2 but here we should hit cases above 2 so lets just say 2 is the max
makeString badArgsList = throwError $ NumArgs 2 badArgsList

-- TODO(emi): the full number stack is missing again (bcs im not sure how to do that yet aaaaa)
eqv :: [LispVal] -> ThrowsError LispVal
eqv [(Bool arg1), (Bool arg2)] = return $ Bool $ arg1 == arg2
eqv [(Number arg1), (Number arg2)] = return $ Bool $ arg1 == arg2
eqv [(String arg1), (String arg2)] = return $ Bool $ arg1 == arg2
eqv [(Atom arg1), (Atom arg2)] = return $ Bool $ arg1 == arg2
eqv [(DottedList xs x), (DottedList ys y)] = eqv [List $ xs ++ [x], List $ ys ++ [y]]
eqv listPair@[List _, List _] = eqvList eqv listPair
eqv [_, _] = return $ Bool False
eqv badArgList = throwError $ NumArgs 2 badArgList

equal :: [LispVal] -> ThrowsError LispVal
equal listPair@[List _, List _] = eqvList equal listPair
equal [(DottedList xs x), (DottedList ys y)] = equal [List $ xs ++ [x], List $ ys ++ [y]]
equal [arg1, arg2] = do
  primitiveEquals <-
    liftM or $
      mapM
        (unpackEquals arg1 arg2)
        [AnyUnpacker unpackNum, AnyUnpacker unpackString, AnyUnpacker unpackBool]
  eqvEquals <- eqv [arg1, arg2]
  case eqvEquals of
    Bool x -> return $ Bool $ (primitiveEquals || x)
    _ -> return $ Bool $ primitiveEquals
equal badArgList = throwError $ NumArgs 2 badArgList

eqvList :: ([LispVal] -> ThrowsError LispVal) -> [LispVal] -> ThrowsError LispVal
eqvList equalFunc [(List xs), (List ys)] = return $ Bool $ (length xs == length ys) && (all eqvPair $ zip xs ys)
  where
    eqvPair (x, y) = case equalFunc [x, y] of
      Left _ -> False
      Right (Bool val) -> val
      _ -> False
eqvList _ [] = throwError $ NumArgs 2 []
eqvList _ singleItemList@[_] = throwError $ NumArgs 2 singleItemList
eqvList _ [arg1, _] = throwError $ TypeMismatch "list" arg1
eqvList _ badArgsList = throwError $ NumArgs 2 badArgsList

-- Error Checking and Exceptions Chapter:
data LispError
  = NumArgs Integer [LispVal]
  | TypeMismatch String LispVal
  | Parser ParseError
  | BadSpecialForm String LispVal
  | NotFunction String String
  | UnboundVar String String
  | Default String

showError :: LispError -> String
showError (UnboundVar message var) = message ++ ": " ++ var
showError (BadSpecialForm message form) = message ++ ": " ++ show form
showError (NotFunction message func) = message ++ ": " ++ func
showError (NumArgs expected found) = "Expected " ++ show expected ++ " args; found values: " ++ unwordsList found
showError (TypeMismatch expected found) = "Invalid type: expected " ++ expected ++ " found: " ++ show found
showError (Parser parseError) = "Parse error at " ++ show parseError
showError (Default message) = "Error: " ++ message

instance Show LispError where show = showError

-- NOTE(emi): this is partially applied ThrowsError still takes one more type (which will the be right type)
type ThrowsError = Either LispError

trapError :: (MonadError e m, Show e) => m String -> m String
trapError action = catchError action (return . show)

-- NOTE(emi): `purposefully` undefined for Left since we only wanna call it on rights
extractValue :: ThrowsError a -> a
extractValue (Right val) = val
extractValue (Left err) = error $ "extractValue: called on Left: " ++ show err
