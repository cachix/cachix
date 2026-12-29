module Cachix.Client.Terminal
  ( isCI,
    isDumbTerminal,
    useInteractiveProgress,
    useInteractiveProgressForHandles,
  )
where

import Data.Char qualified as Char
import Protolude
import System.Environment (lookupEnv)
import System.IO (hIsTerminalDevice)
import Prelude (String)

isCI :: Maybe String -> Bool
isCI = maybe False $ \value -> fmap Char.toLower value `elem` ["true", "1"]

isDumbTerminal :: Maybe String -> Bool
isDumbTerminal = maybe False $ \value -> fmap Char.toLower value == "dumb"

useInteractiveProgress :: Handle -> IO Bool
useInteractiveProgress hdl = useInteractiveProgressForHandles [hdl]

useInteractiveProgressForHandles :: [Handle] -> IO Bool
useInteractiveProgressForHandles hdls = do
  allTerminals <- and <$> traverse hIsTerminalDevice hdls
  runningInCI <- isCI <$> lookupEnv "CI"
  dumbTerm <- isDumbTerminal <$> lookupEnv "TERM"
  return $ allTerminals && not runningInCI && not dumbTerm
