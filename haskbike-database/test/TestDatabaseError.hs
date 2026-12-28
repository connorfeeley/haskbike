{-# LANGUAGE BlockArguments   #-}
{-# LANGUAGE FlexibleContexts #-}

module TestDatabaseError
     ( unit_classifyDbExceptionAsync
     , unit_classifyDbExceptionIOException
     , unit_classifyDbExceptionQueryAndDecodeErrors
     , unit_classifyDbExceptionSqlStates
     , unit_classifyDbExceptionUnexpected
     , unit_insertQueryLogIdempotent
     , unit_insertStationStatusForwardOnly
     , unit_insertSystemInformationIdempotent
     , unit_isTransientDbException
     , unit_shouldPurgePool
     ) where

import           Control.Exception                      ( AsyncException (..), ErrorCall (..), displayException,
                                                          toException )
import           Control.Lens                           ( (^.) )
import           Control.Monad                          ( void )

import qualified Data.Aeson                             as Aeson
import           Data.ByteString                        ( ByteString )
import           Data.Time

import           Database.Beam.Backend.SQL.Row          ( BeamRowReadError (..), ColumnParseError (..) )
import           Database.PostgreSQL.Simple             ( ExecStatus (..), FormatError (..), QueryError (..),
                                                          ResultError (..), SqlError (..) )

import           Effectful

import           Haskbike.API.ResponseWrapper
import           Haskbike.API.Utils                     ( StationStatusSimple (..), baseStatus,
                                                          stationStatusFromSimple )
import           Haskbike.Database.BikeShare            ( bikeshareQueryLog, bikeshareSystemInformation,
                                                          bikeshareSystemInformationCount )
import           Haskbike.Database.EndpointQueried      ( EndpointQueried (..) )
import           Haskbike.Database.Error
import           Haskbike.Database.Operations
import           Haskbike.Database.Operations.QueryLogs ( insertQueryLogIdempotentPg )
import           Haskbike.Database.Tables.QueryLogs     ( QueryResult (..) )
import           Haskbike.Database.Tables.StationStatus ( statusLastReported )
import           Haskbike.Database.Test.Utils
import           Haskbike.Effects.Database              ( withPostgresTransaction )

import           Test.Tasty.HUnit


mkSqlError :: ByteString -> ByteString -> SqlError
mkSqlError st msg = SqlError st FatalError msg "" ""


unit_classifyDbExceptionAsync :: IO ()
unit_classifyDbExceptionAsync = do
  assertEqual "ThreadKilled is not a database failure" Nothing
    (classifyDbException (toException ThreadKilled))
  assertEqual "UserInterrupt is not a database failure" Nothing
    (classifyDbException (toException UserInterrupt))


unit_classifyDbExceptionIOException :: IO ()
unit_classifyDbExceptionIOException = do
  let ioe = userError "connection reset"
  assertEqual "IOException is a transient connection error"
    (Just (DbTransient (ConnectionIOError (displayException ioe))))
    (classifyDbException (toException ioe))


unit_classifyDbExceptionSqlStates :: IO ()
unit_classifyDbExceptionSqlStates = do
  let expectTransient st expected =
        assertEqual ("SQLSTATE " <> show st)
          (Just (DbTransient expected))
          (classifyDbException (toException (mkSqlError st "boom")))
      expectPermanent st =
        assertEqual ("SQLSTATE " <> show st)
          (Just (DbPermanent (SqlStateError st "boom")))
          (classifyDbException (toException (mkSqlError st "boom")))

  expectTransient "" DisconnectedSqlError
  expectTransient "08006" (ConnectionSqlState "08006")
  expectTransient "08P01" (ConnectionSqlState "08P01")
  expectTransient "57P01" (ServerShuttingDown "57P01")
  expectTransient "57P02" (ServerShuttingDown "57P02")
  expectTransient "57P03" (ServerShuttingDown "57P03")
  expectTransient "53300" (ServerTooBusy "53300")
  expectTransient "53400" (ServerTooBusy "53400")
  expectTransient "25006" (ReadOnlyTransaction "25006")
  expectTransient "40001" (SerializationOrDeadlock "40001")
  expectTransient "40P01" (SerializationOrDeadlock "40P01")

  mapM_ expectPermanent ["23505", "42P01", "22P02"]


unit_classifyDbExceptionQueryAndDecodeErrors :: IO ()
unit_classifyDbExceptionQueryAndDecodeErrors = do
  let formatErr = FormatError "bad format" "SELECT 1" []
      queryErr  = QueryError "bad query" "SELECT 1"
      resultErr = Incompatible "int4" Nothing "col" "Text" "mismatch"
      beamErr   = BeamRowReadError Nothing ColumnUnexpectedNull

  assertEqual "FormatError is a permanent format failure"
    (Just (DbPermanent (QueryFormatError (displayException formatErr))))
    (classifyDbException (toException formatErr))
  assertEqual "QueryError is a permanent format failure"
    (Just (DbPermanent (QueryFormatError (displayException queryErr))))
    (classifyDbException (toException queryErr))
  assertEqual "ResultError is a permanent row decode failure"
    (Just (DbPermanent (RowDecodeError (displayException resultErr))))
    (classifyDbException (toException resultErr))
  assertEqual "BeamRowReadError is a permanent row decode failure"
    (Just (DbPermanent (RowDecodeError (displayException beamErr))))
    (classifyDbException (toException beamErr))


unit_classifyDbExceptionUnexpected :: IO ()
unit_classifyDbExceptionUnexpected = do
  let err = ErrorCall "boom"
  assertEqual "Other synchronous exceptions are permanent"
    (Just (DbPermanent (UnexpectedDbError (displayException err))))
    (classifyDbException (toException err))


unit_isTransientDbException :: IO ()
unit_isTransientDbException = do
  assertBool "Transient SQLSTATE is transient"
    (isTransientDbException (toException (mkSqlError "57P03" "shutdown")))
  assertBool "Permanent SQLSTATE is not transient"
    (not (isTransientDbException (toException (mkSqlError "23505" "unique"))))
  assertBool "Async exception is not transient"
    (not (isTransientDbException (toException ThreadKilled)))


unit_shouldPurgePool :: IO ()
unit_shouldPurgePool = do
  assertEqual "Serialization and deadlock keep pooled connections"
    [False, False]
    (map shouldPurgePool [SerializationOrDeadlock "40001", SerializationOrDeadlock "40P01"])
  mapM_ (\r -> assertEqual ("Purge pool for " <> show r) True (shouldPurgePool r))
    [ ConnectionIOError "reset"
    , ServerShuttingDown "57P01"
    , ConnectionSqlState "08006"
    , ServerTooBusy "53300"
    , ReadOnlyTransaction "25006"
    , DisconnectedSqlError
    ]


unit_insertSystemInformationIdempotent :: IO ()
unit_insertSystemInformationIdempotent = withTempDbM Silent setupTestDatabase $ do
  status <- liftIO $ getDecodedFileSystemInformation "test/json/system_information.json"
  let reported = status ^. respLastUpdated
      info     = status ^. respData

  first <- withPostgresTransaction $ insertSystemInformationIdempotentPg reported info
  liftIO $ assertEqual "First insert writes both tables" 2 first

  second <- withPostgresTransaction $ insertSystemInformationIdempotentPg reported info
  liftIO $ assertEqual "Repeat insert for the same reported time is a no-op" 0 second

  infoRows  <- queryRowCount bikeshareSystemInformation
  countRows <- queryRowCount bikeshareSystemInformationCount
  liftIO $ assertEqual "Each table holds one row" (1, 1) (infoRows, countRows)


unit_insertQueryLogIdempotent :: IO ()
unit_insertQueryLogIdempotent = withTempDbM Silent setupTestDatabase $ do
  let t         = UTCTime (fromGregorian 2024 05 01) 0
      success   = QuerySuccess t StationStatusEP
      failure m = QueryFailure t StationStatusEP m Aeson.Null

  s1 <- withPostgresTransaction $ insertQueryLogIdempotentPg success
  s2 <- withPostgresTransaction $ insertQueryLogIdempotentPg success
  liftIO $ do
    assertEqual "First success insert returns a row" 1 (length s1)
    assertEqual "Repeat success insert is a no-op" 0 (length s2)

  f1 <- withPostgresTransaction $ insertQueryLogIdempotentPg (failure "err-1")
  f2 <- withPostgresTransaction $ insertQueryLogIdempotentPg (failure "err-1")
  f3 <- withPostgresTransaction $ insertQueryLogIdempotentPg (failure "err-2")
  liftIO $ do
    assertEqual "First failure insert returns a row" 1 (length f1)
    assertEqual "Identical failure insert is a no-op" 0 (length f2)
    assertEqual "Failure with a different message inserts a new row" 1 (length f3)

  rows <- queryRowCount bikeshareQueryLog
  liftIO $ assertEqual "Query log holds one success and two distinct failures" 3 rows


unit_insertStationStatusForwardOnly :: IO ()
unit_insertStationStatusForwardOnly = withTempDbM Silent setupTestDatabase $ do
  let tInfo = UTCTime (fromGregorian 2024 06 01) 0
      tOld  = UTCTime (fromGregorian 2024 06 01) 60
      tNew  = UTCTime (fromGregorian 2024 06 01) 120
      mkStatus t =
        stationStatusFromSimple baseStatus
          (StationStatusSimple 7001 t 0 5 0 10 0 5 0 0)

  void $ insertStationInformation [(tInfo, manualStationInformation)]
  void $ insertStationStatus [mkStatus tNew]
  void $ withPostgresTransaction $ insertStationStatusPg [mkStatus tOld]

  latest <- queryStationStatusLatest 7001
  liftIO $ assertEqual "station_lookup was not regressed by the older status"
    (Just tNew)
    ((^. statusLastReported) <$> latest)
