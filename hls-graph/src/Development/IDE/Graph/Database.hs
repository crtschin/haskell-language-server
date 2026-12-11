module Development.IDE.Graph.Database(
    ShakeDatabase,
    ShakeValue,
    ShakeBuild (..),
    shakeNewDatabase,
    withShakeBuild,
    shakeProfileDatabase,
    shakeGetBuildStep,
    shakeGetDatabaseKeys,
    shakeGetDirtySet,
    shakeGetCleanKeys
    ,shakeGetBuildEdges) where
import           Control.Concurrent.Async                (wait, withAsync)
import           Control.Concurrent.STM.Stats            (readTVarIO)
import           Control.Monad                           (void)
import           Data.Dynamic
import           Data.Maybe
import           Development.IDE.Graph.Classes           ()
import           Development.IDE.Graph.Internal.Action
import           Development.IDE.Graph.Internal.Database
import           Development.IDE.Graph.Internal.Key
import           Development.IDE.Graph.Internal.Options
import           Development.IDE.Graph.Internal.Profile  (writeProfile)
import           Development.IDE.Graph.Internal.Rules
import           Development.IDE.Graph.Internal.Types


-- Placeholder to be the 'extra' if the user doesn't set it
data NonExportedType = NonExportedType

shakeNewDatabase :: ShakeOptions -> Rules () -> IO ShakeDatabase
shakeNewDatabase opts rules = do
    let extra = fromMaybe (toDyn NonExportedType) $ shakeExtra opts
    (theRules, actions) <- runRules extra rules
    db <- newDatabase extra theRules
    pure $ ShakeDatabase actions db

-- | Returns the set of dirty keys annotated with their age (in # of builds)
shakeGetDirtySet :: ShakeDatabase -> IO [(Key, Int)]
shakeGetDirtySet (ShakeDatabase _ db) =
    Development.IDE.Graph.Internal.Database.getDirtySet db

-- | Returns the build number
shakeGetBuildStep :: ShakeDatabase -> IO Int
shakeGetBuildStep (ShakeDatabase _ db) = do
    Step s <- readTVarIO $ databaseStep db
    return s

-- | A build started by 'withShakeBuild'
data ShakeBuild = ShakeBuild
    { runInBuild  :: forall a. Action a -> IO a
    , waitInitial :: IO ()
      -- ^ Wait for the actions the build started with, rethrowing their exception
    }

-- | Start a build that runs the rules' actions and the given ones alongside
-- the body. The body can run more actions in the same build. Leaving the body
-- cancels the build.
--
-- Assumes that the database is not running a build
withShakeBuild
    :: Maybe [Key]
      -- ^ Set of keys changed since last run. 'Nothing' means everything has changed
    -> ShakeDatabase
    -> [Action ()]
    -> (ShakeBuild -> IO a)
    -> IO a
withShakeBuild keysChanged (ShakeDatabase ruleActions db) actions body = do
    incDatabase db keysChanged
    withAsync (runActions db (ruleActions ++ actions)) $ \initial ->
        body ShakeBuild
            { runInBuild = runAction db
            , waitInitial = void $ wait initial
            }

-- | Given a 'ShakeDatabase', write an HTML profile to the given file about the latest run.
shakeProfileDatabase :: ShakeDatabase -> FilePath -> IO ()
shakeProfileDatabase (ShakeDatabase _ s) file = writeProfile file s

-- | Returns the clean keys in the database
shakeGetCleanKeys :: ShakeDatabase -> IO [(Key, Result )]
shakeGetCleanKeys (ShakeDatabase _ db) = do
    keys <- getDatabaseValues db
    return [ (k,res) | (k, Clean res) <- keys]

-- | Returns the total count of edges in the build graph
shakeGetBuildEdges :: ShakeDatabase -> IO Int
shakeGetBuildEdges (ShakeDatabase _ db) = do
    keys <- getDatabaseValues db
    let ress = mapMaybe (getResult . snd) keys
    return $ sum $ map (lengthKeySet . getResultDepsDefault mempty . resultDeps) ress

-- | Returns an approximation of the database keys,
--   annotated with how long ago (in # builds) they were visited
shakeGetDatabaseKeys :: ShakeDatabase -> IO [(Key, Int)]
shakeGetDatabaseKeys (ShakeDatabase _ db) = getKeysAndVisitAge db
