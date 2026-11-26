-- | Yoga.Postgres.PostgresOm for Go's `OmIO`: the connection comes from the context's
-- | `postgresConnection`.
module Yoga.Postgres.PostgresOmIO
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
import Yoga.Go.HTTP.OmIO (OmIO, liftIO)
import Yoga.JSON (class ReadForeign)
import Yoga.Postgres as PG
import Yoga.Postgres.IO as PGIO
import Yoga.Postgres.OmIO as OmIO

type WithConnection r = { postgresConnection :: PG.Connection | r }

query :: forall @a r err. ReadForeign a => PG.SQL -> Array PG.PGValue -> OmIO (WithConnection r) (parseError :: MultipleErrors | err) (Array a)
query sql ps = ask >>= \{ postgresConnection } -> OmIO.query sql ps postgresConnection

queryOne :: forall @a r err. ReadForeign a => PG.SQL -> Array PG.PGValue -> OmIO (WithConnection r) (parseError :: MultipleErrors | err) (Maybe a)
queryOne sql ps = ask >>= \{ postgresConnection } -> OmIO.queryOne sql ps postgresConnection

execute :: forall r err. PG.SQL -> Array PG.PGValue -> OmIO (WithConnection r) err Int
execute sql ps = ask >>= \{ postgresConnection } -> OmIO.execute sql ps postgresConnection

executeSimple :: forall r err. PG.SQL -> OmIO (WithConnection r) err Int
executeSimple sql = ask >>= \{ postgresConnection } -> OmIO.executeSimple sql postgresConnection

-- | Runs the action in a transaction on the context's connection: it commits when the action
-- | returns, and rolls back when it fails or throws.
transaction :: forall r err a. (PG.Transaction -> OmIO (WithConnection r) err a) -> OmIO (WithConnection r) err a
transaction action = ask >>= \{ postgresConnection } -> OmIO.transaction action postgresConnection

begin :: forall r err. OmIO (WithConnection r) err PG.Transaction
begin = ask >>= \{ postgresConnection } -> liftIO (PGIO.begin postgresConnection)

commit :: forall ctx err. PG.Transaction -> OmIO ctx err Unit
commit txn = liftIO (PGIO.commit txn)

rollback :: forall ctx err. PG.Transaction -> OmIO ctx err Unit
rollback txn = liftIO (PGIO.rollback txn)
