-- | Yoga.Postgres.PostgresOm for Go's `Mog`: the connection comes from the context's
-- | `postgresConnection`.
module Yoga.Postgres.PostgresMog
  ( query
  , queryOne
  , execute
  , executeSimple
  , transaction
  , begin
  , commit
  , rollback
  ) where

import Prelude

import Control.Monad.Reader (ask)
import Data.Maybe (Maybe)
import Foreign (MultipleErrors)
import Mog (Mog, liftIO)
import Yoga.JSON (class ReadForeign)
import Yoga.Postgres as PG
import Yoga.Postgres.IO as PGIO
import Yoga.Postgres.Mog as Mog

type WithConnection r = { postgresConnection :: PG.Connection | r }

query :: forall @a r err. ReadForeign a => PG.SQL -> Array PG.PGValue -> Mog (WithConnection r) (parseError :: MultipleErrors | err) (Array a)
query sql ps = ask >>= \{ postgresConnection } -> Mog.query sql ps postgresConnection

queryOne :: forall @a r err. ReadForeign a => PG.SQL -> Array PG.PGValue -> Mog (WithConnection r) (parseError :: MultipleErrors | err) (Maybe a)
queryOne sql ps = ask >>= \{ postgresConnection } -> Mog.queryOne sql ps postgresConnection

execute :: forall r err. PG.SQL -> Array PG.PGValue -> Mog (WithConnection r) err Int
execute sql ps = ask >>= \{ postgresConnection } -> Mog.execute sql ps postgresConnection

executeSimple :: forall r err. PG.SQL -> Mog (WithConnection r) err Int
executeSimple sql = ask >>= \{ postgresConnection } -> Mog.executeSimple sql postgresConnection

-- | Runs the action in a transaction on the context's connection: it commits when the action
-- | returns, and rolls back when it fails or throws.
transaction :: forall r err a. (PG.Transaction -> Mog (WithConnection r) err a) -> Mog (WithConnection r) err a
transaction action = ask >>= \{ postgresConnection } -> Mog.transaction action postgresConnection

begin :: forall r err. Mog (WithConnection r) err PG.Transaction
begin = ask >>= \{ postgresConnection } -> liftIO (PGIO.begin postgresConnection)

commit :: forall ctx err. PG.Transaction -> Mog ctx err Unit
commit txn = liftIO (PGIO.commit txn)

rollback :: forall ctx err. PG.Transaction -> Mog ctx err Unit
rollback txn = liftIO (PGIO.rollback txn)
