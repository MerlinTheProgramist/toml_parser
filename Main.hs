import Parser
import System.IO (readFile)
import System.Environment (getArgs)
import System.Exit
import Data.Either


main = do
  args <- getArgs
  
  if "-h" `elem` args || null args then do
    putStrLn "Just provide the file path"
    exitSuccess
  else do
    toml <- parseFile (head args) tomlParser 
    putStrLn (show $! fromRight (TomlArray []) toml)

