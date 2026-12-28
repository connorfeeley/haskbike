-- | Classification of database failures for resilience decisions.

module Haskbike.Database.Error
     ( DbFailureKind (..)
     , PermanentReason (..)
     , TransientReason (..)
     , classifyDbException
     , isTransientDbException
     , shouldPurgePool
     ) where

import           Control.Exception             ( IOException, SomeAsyncException, SomeException, displayException,
                                                 fromException )

import           Data.ByteString               ( ByteString )
import qualified Data.ByteString               as BS

import           Database.Beam.Backend.SQL.Row ( BeamRowReadError )
import           Database.PostgreSQL.Simple    ( FormatError, QueryError, ResultError, SqlError (..) )


data DbFailureKind
  = DbTransient !TransientReason
  | DbPermanent !PermanentReason
  deriving (Eq, Show)

data TransientReason
  = ConnectionIOError !String
  | ServerShuttingDown !ByteString
  | ConnectionSqlState !ByteString
  | ServerTooBusy !ByteString
  | ReadOnlyTransaction !ByteString
  | DisconnectedSqlError
  | SerializationOrDeadlock !ByteString
  deriving (Eq, Show)

data PermanentReason
  = SqlStateError !ByteString !ByteString
  | QueryFormatError !String
  | RowDecodeError !String
  | UnexpectedDbError !String
  deriving (Eq, Show)


-- | Classify a synchronous database exception. Async exceptions return 'Nothing' so cancellation
-- is never swallowed.
classifyDbException :: SomeException -> Maybe DbFailureKind
classifyDbException ex
  | Just (_ :: SomeAsyncException) <- fromException ex = Nothing
  | Just (ioe :: IOException)      <- fromException ex = Just (DbTransient (ConnectionIOError (displayException ioe)))
  | Just (sqlErr :: SqlError)      <- fromException ex = Just (classifySqlError sqlErr)
  | Just (err :: FormatError)      <- fromException ex = Just (DbPermanent (QueryFormatError (displayException err)))
  | Just (err :: QueryError)       <- fromException ex = Just (DbPermanent (QueryFormatError (displayException err)))
  | Just (err :: ResultError)      <- fromException ex = Just (DbPermanent (RowDecodeError (displayException err)))
  | Just (err :: BeamRowReadError) <- fromException ex = Just (DbPermanent (RowDecodeError (displayException err)))
  | otherwise                                          = Just (DbPermanent (UnexpectedDbError (displayException ex)))

classifySqlError :: SqlError -> DbFailureKind
classifySqlError sqlErr
  | BS.null st = DbTransient DisconnectedSqlError
  | st `elem` shutdownStates = DbTransient (ServerShuttingDown st)
  | st `elem` busyStates = DbTransient (ServerTooBusy st)
  | st == "25006" = DbTransient (ReadOnlyTransaction st)
  | "08" `BS.isPrefixOf` st = DbTransient (ConnectionSqlState st)
  | st `elem` serializationStates = DbTransient (SerializationOrDeadlock st)
  | otherwise = DbPermanent (SqlStateError st (sqlErrorMsg sqlErr))
  where
    st = sqlState sqlErr
    shutdownStates = ["57P01", "57P02", "57P03"]
    busyStates = ["53300", "53400"]
    serializationStates = ["40001", "40P01"]

isTransientDbException :: SomeException -> Bool
isTransientDbException ex =
  case classifyDbException ex of
    Just (DbTransient _) -> True
    _                    -> False

-- | Whether a transient failure invalidates idle pooled connections.
shouldPurgePool :: TransientReason -> Bool
shouldPurgePool (SerializationOrDeadlock _) = False
shouldPurgePool _                           = True
