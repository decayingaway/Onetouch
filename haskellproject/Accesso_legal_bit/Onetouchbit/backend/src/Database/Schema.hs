module Database.Schema
  ( -- * Database Initialization
    initializeDatabase
  , runMigrations

    -- * Connection Pool
  , createConnectionPool
  , withConnection

    -- * Queries
  , runQuery
  , runTransaction
  ) where

import Control.Monad.IO.Class (MonadIO, liftIO)
import Control.Monad.Logger (runStdoutLoggingT, LoggingT)
import Data.Pool (Pool)
import Data.Text (Text)
import Database.Persist.Sqlite (SqlBackend, runSqlite, runMigration, createSqlitePool)
import Database.Persist.Sql (runSqlPool, SqlPersistT)

import Config (DatabaseConfig(..))
import Database.Models (migrateAll)

--------------------------------------------------------------------------------
-- Database Initialization
--------------------------------------------------------------------------------

-- | Initialize database and run migrations
initializeDatabase :: DatabaseConfig -> IO (Pool SqlBackend)
initializeDatabase config = runStdoutLoggingT $ do
  -- Create connection pool
  pool <- createConnectionPool config

  -- Run migrations
  runSqlPool (runMigration migrateAll) pool

  pure pool

-- | Run database migrations
runMigrations :: Pool SqlBackend -> IO ()
runMigrations pool = runStdoutLoggingT $
  runSqlPool (runMigration migrateAll) pool

--------------------------------------------------------------------------------
-- Connection Pool
--------------------------------------------------------------------------------

-- | Create a database connection pool
createConnectionPool :: MonadIO m => DatabaseConfig -> LoggingT m (Pool SqlBackend)
createConnectionPool config = case dbType config of
  "sqlite" -> createSqlitePool (dbConnectionString config) (dbPoolSize config)
  "postgresql" -> error "PostgreSQL not yet implemented - use sqlite for development"
  other -> error $ "Unknown database type: " <> show other

-- | Run an action with a database connection from the pool
withConnection :: Pool SqlBackend -> SqlPersistT IO a -> IO a
withConnection = flip runSqlPool

--------------------------------------------------------------------------------
-- Query Helpers
--------------------------------------------------------------------------------

-- | Run a database query
runQuery :: MonadIO m => Pool SqlBackend -> SqlPersistT IO a -> m a
runQuery pool query = liftIO $ runSqlPool query pool

-- | Run a database transaction
runTransaction :: MonadIO m => Pool SqlBackend -> SqlPersistT IO a -> m a
runTransaction = runQuery  -- SqlPersistT already runs in a transaction

--------------------------------------------------------------------------------
-- Notes on Production Database Setup
--------------------------------------------------------------------------------

{-
Production Database Requirements:

1. PostgreSQL Configuration:
   - Use RDS/Cloud SQL managed service
   - Enable encryption at rest
   - Configure SSL/TLS for connections
   - Set up read replicas for scaling
   - Enable point-in-time recovery

2. Connection Pool Settings:
   - Pool size based on expected load
   - Connection timeout configuration
   - Health check intervals

3. Security:
   - Separate read-only and read-write accounts
   - Row-level security policies
   - Audit logging at database level

4. Backup Strategy:
   - Daily automated backups
   - Cross-region backup replication
   - Regular backup restoration tests
-}
