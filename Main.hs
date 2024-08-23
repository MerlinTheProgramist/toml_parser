import Parser
import System.IO (readFile)
import System.Environment (getArgs)
import System.Exit


main = do
  args <- getArgs
  
  if "-h" `elem` args || null args then do
    putStrLn "Just provide the file path"
    exitSuccess
  else do
    toml <- parseFile (head args) tomlParser 
    print toml

