module Main where
import Text.Read
import Debug.Trace
import Data.Char
import Data.Maybe
import Data.List.Split (splitWhen, splitOn)
import System.IO
import System.Random
import System.Environment
import System.Random (randomRIO)
import System.Process (readProcess)

type Key = [String]
type Token = String
type Chain = [(Key, [Token])]
type Model = (Int,Chain)

--------------------------
-- Level N Markov Model --
--------------------------

--get random element of list
randomFrom :: [a] -> IO a
randomFrom lst =
  do index <- randomRIO (0,length lst-1)
     return (lst!!index)

--extract the [Token] corresponding to k
extract :: Key -> Chain -> Maybe ([Token], Chain)
extract k [] = Nothing
extract k ((key,val):chain)
  | k == key  = Just (val,chain)
  | otherwise = 
      do (vs,chain') <- extract k chain
         return (vs,(key,val):chain')

---add (k,t) to chain
addToChain :: Key -> Token -> Chain -> Chain
addToChain k t c =
  case extract k c of
    Nothing -> (k,[t]):c
    Just (vs,c') -> (k,t:vs):c'

--format output of input.txt
cleanText :: String -> [String]
cleanText text = [map toLower $ filter isAlpha w | w <- splitWhen isExtSpace text, not $ null w]
  where isExtSpace c = c `elem` "-" || isSpace c

--turn input.txt into a model
buildModel :: String -> Int -> Model
buildModel text n = 
  case (length text > n, cleanText text) of 
    (True, words) -> aux (take n words) (drop n words) []
    _ -> error "Radically insufficient model."
  where aux :: [String] -> [String] -> Chain -> Model
        aux key [] chain = (n, chain)
        aux key (t:ts) chain = 
           let nextKey = drop 1 $ key ++ [t]
               newChain = addToChain key t chain
           in aux nextKey ts newChain

--print chain in readable format
showChain :: Chain -> IO ()
showChain [] = do return ()
showChain ((key,value):chain) = do
  putStrLn $ "Key: " ++ (show key) ++ "; Value: " ++ (show value)
  showChain chain

--format as LISP input
lispify ::  String -> String
lispify (c:cs) = '(':(toUpper c):(if (last cs) == ')' then cs else cs ++ ")")

--Generates the response
--keys are n words; value is the list of words following the key sequence
generateResponseLn :: Key -> Model -> Int -> IO String
generateResponseLn keys (n,c) i = fmap (lispify.unwords) (gen keys i [])
  where gen :: Key -> Int -> [String] -> IO [String]
        gen keys 0 resp = return ((reverse resp) ++ keys)
        gen keys@(k:ks) i resp = 
          case lookup keys c of
            Nothing -> return $ traceShow "Ran out of words!" []
            Just vals -> 
              do nt <- randomFrom vals
                 gen (ks ++ [nt]) (i-1) (k:resp)


main :: IO()
main = do
    args <- getArgs
    text <- readFile "input.txt"
    out_size <- getStdRandom (randomR (10,50))
    let in_size = length args
        model = buildModel text in_size
        keys = map fst $ snd model
    key <- randomFrom keys

    generation <- generateResponseLn key model out_size
    putStrLn $ "Markov:\n" ++ generation
    shrinkResponse <- readProcess "sbcl" ["--script", "shrink.lisp", generation] ""
    return ()
