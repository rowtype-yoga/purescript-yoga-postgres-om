-- | Yoga.Postgres.Om for Go's `OmIO`, the Om of yoga-go-http-om's handlers: queries whose rows
-- | yoga-json reads, failing in the `parseError` channel, on the handler's own goroutine.
module Yoga.Postgres.OmIO
  ( query
  , queryOne
  , unsafe
  , execute
  , executeSimple
  , transaction
  , txQuery
  , txQuerySimple
  , txExecute
  , readRow
  , throwParseErrors
  , module Yoga.Postgres
  ) where

import Prelude

import Control.Monad.Error.Class (throwError)
import Control.Monad.Reader (ask)
import Data.Either (Either(..), either)
import Data.Traversable (traverse)
import Data.Variant (inj, on)
import Effect.Exception (error)
import Foreign (Foreign, MultipleErrors)
import Go.IO (onException, throwIO)
import Type.Proxy (Proxy(..))
import Yoga.Go.HTTP.OmIO (OmIO, liftIO, runOmIO)
import Yoga.JSON (class ReadForeign)
import Yoga.JSON as JSON
import Yoga.Postgres (Connection, PGValue, QueryResult, SQL(..), Transaction, param, params, toPGValue)
import Yoga.Postgres.IO as PGIO
import Data.Maybe (Maybe(..))

-- | Every row the statement returns, read as an `a`.
query :: forall @a ctx err. ReadForeign a => SQL -> Array PGValue -> Connection -> OmIO ctx (parseError :: MultipleErrors | err) (Array a)
query sql ps conn = liftIO (PGIO.query sql ps conn) >>= _.rows >>> traverse readRow

queryOne :: forall @a ctx err. ReadForeign a => SQL -> Array PGValue -> Connection -> OmIO ctx (parseError :: MultipleErrors | err) (Maybe a)
queryOne sql ps conn = liftIO (PGIO.queryOne sql ps conn) >>= traverse readRow

-- | The one row the statement returns. It throws when there is none.
unsafe :: forall @a ctx err. ReadForeign a => SQL -> Array PGValue -> Connection -> OmIO ctx (parseError :: MultipleErrors | err) a
unsafe sql ps conn = liftIO (PGIO.unsafe sql ps conn) >>= readRow

execute :: forall ctx err. SQL -> Array PGValue -> Connection -> OmIO ctx err Int
execute sql ps conn = liftIO (PGIO.execute sql ps conn)

executeSimple :: forall ctx err. SQL -> Connection -> OmIO ctx err Int
executeSimple sql conn = liftIO (PGIO.executeSimple sql conn)

-- | Runs the action in a transaction. It commits when the action returns, and rolls back when
-- | the action fails in any channel or throws.
transaction :: forall ctx err a. (Transaction -> OmIO ctx err a) -> Connection -> OmIO ctx err a
transaction action conn = do
  context <- ask
  txn <- liftIO (PGIO.begin conn)
  outcome <- liftIO (runOmIO context (action txn) `onException` PGIO.rollback txn)
  case outcome of
    Left failure -> liftIO (PGIO.rollback txn) *> throwError failure
    Right value -> liftIO (PGIO.commit txn) $> value

txQuery :: forall @a ctx err. ReadForeign a => SQL -> Array PGValue -> Transaction -> OmIO ctx (parseError :: MultipleErrors | err) (Array a)
txQuery sql ps txn = liftIO (PGIO.txQuery sql ps txn) >>= _.rows >>> traverse readRow

txQuerySimple :: forall ctx err. SQL -> Transaction -> OmIO ctx err QueryResult
txQuerySimple sql txn = liftIO (PGIO.txQuerySimple sql txn)

txExecute :: forall ctx err. SQL -> Array PGValue -> Transaction -> OmIO ctx err Int
txExecute sql ps txn = liftIO (PGIO.txExecute sql ps txn)

-- | Turns the `parseError` channel into exceptions. A row that doesn't fit its type is a bug, which
-- | a yoga-go-http-om handler answers with a 500, so handlers don't need a parseError response.
throwParseErrors :: forall ctx e err a. Show e => OmIO ctx (parseError :: e | err) a -> OmIO ctx err a
throwParseErrors action = do
  context <- ask
  outcome <- liftIO (runOmIO context action)
  case outcome of
    Right value -> pure value
    Left failure -> failure # on (Proxy :: Proxy "parseError") (\errors -> liftIO (throwIO (error (show errors)))) throwError

-- | A row read with yoga-json, failing in the `parseError` channel.
readRow :: forall @a ctx err. ReadForeign a => Foreign -> OmIO ctx (parseError :: MultipleErrors | err) a
readRow row = JSON.read row # either parseError pure
  where
  parseError errors = throwError (inj (Proxy :: Proxy "parseError") errors)
