-- | Yoga.Postgres.TypedQueryOm for Go's `OmIO`: yoga-sql-types queries on the context's
-- | `postgresConnection`, their rows read with yoga-json, failing in the `parseError` channel.
module Yoga.Postgres.TypedQueryOmIO
  ( executeSql
  , executeSqlOne
  , executeMutation
  , executeSqlRaw
  ) where

import Prelude

import Control.Monad.Error.Class (throwError)
import Control.Monad.Reader (ask)
import Data.Either (Either, either)
import Data.Map (Map)
import Data.Maybe (Maybe)
import Data.Variant (inj)
import Heterogeneous.Folding (class HFoldlWithIndex)
import Type.Proxy (Proxy(..))
import Yoga.Go.HTTP.OmIO (OmIO, liftIO)
import Yoga.JSON (class ReadForeign)
import Yoga.Postgres as PG
import Yoga.Postgres.TypedQuery.IO as TypedIO
import Yoga.SQL.PostgresTypes (SQLParameter, SQLQuery, TurnIntoSQLParam)

type WithConnection r = { postgresConnection :: PG.Connection | r }

-- | Every row the query returns, read as a `result`.
executeSql
  :: forall @params @result r err
   . HFoldlWithIndex TurnIntoSQLParam (Map String SQLParameter) { | params } (Map String SQLParameter)
  => ReadForeign result
  => SQLQuery params
  -> { | params }
  -> OmIO (WithConnection r) (parseError :: String | err) (Array result)
executeSql sqlQuery params = do
  { postgresConnection } <- ask
  liftIO (TypedIO.executeSql @params @result sqlQuery params postgresConnection) >>= orParseError

-- | The row, when the query returns exactly one.
executeSqlOne
  :: forall @params @result r err
   . HFoldlWithIndex TurnIntoSQLParam (Map String SQLParameter) { | params } (Map String SQLParameter)
  => ReadForeign result
  => SQLQuery params
  -> { | params }
  -> OmIO (WithConnection r) (parseError :: String | err) (Maybe result)
executeSqlOne sqlQuery params = do
  { postgresConnection } <- ask
  liftIO (TypedIO.executeSqlOne @params @result sqlQuery params postgresConnection) >>= orParseError

-- | How many rows the statement changed.
executeMutation
  :: forall @params r err
   . HFoldlWithIndex TurnIntoSQLParam (Map String SQLParameter) { | params } (Map String SQLParameter)
  => SQLQuery params
  -> { | params }
  -> OmIO (WithConnection r) err Int
executeMutation sqlQuery params = do
  { postgresConnection } <- ask
  liftIO (TypedIO.executeMutation @params sqlQuery params postgresConnection)

executeSqlRaw
  :: forall @params r err
   . HFoldlWithIndex TurnIntoSQLParam (Map String SQLParameter) { | params } (Map String SQLParameter)
  => SQLQuery params
  -> { | params }
  -> OmIO (WithConnection r) err PG.QueryResult
executeSqlRaw sqlQuery params = do
  { postgresConnection } <- ask
  liftIO (TypedIO.executeSqlRaw @params sqlQuery params postgresConnection)

orParseError :: forall ctx err a. Either String a -> OmIO ctx (parseError :: String | err) a
orParseError = either (\message -> throwError (inj (Proxy :: Proxy "parseError") message)) pure
