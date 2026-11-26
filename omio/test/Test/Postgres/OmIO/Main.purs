module Test.Postgres.OmIO.Main where

import Prelude

import Control.Monad.Error.Class (throwError, try)
import Control.Monad.Reader (ask)
import Data.Either (Either(..), either)
import Data.Maybe (Maybe(..))
import Data.Variant (Variant, inj, on)
import Effect (Effect)
import Effect.Aff (Aff, launchAff_)
import Effect.Exception (Error, error)
import Foreign (MultipleErrors)
import Go.IO (IO, toAff)
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (fail, shouldEqual)
import Test.Spec.Reporter.Console (consoleReporter)
import Test.Spec.Runner (runSpec)
import Type.Proxy (Proxy(..))
import Yoga.Go.HTTP.OmIO (OmIO, liftIO, runOmIO)
import Yoga.Postgres as PG
import Yoga.Postgres.IO as PGIO
import Yoga.Postgres.OmIO as OmIO
import Yoga.Postgres.PostgresOmIO as PostgresOmIO
import Yoga.Postgres.TypedQueryOmIO as TypedOmIO
import Yoga.SQL.PostgresTypes (SQLQuery, int, sql, str, (^))

-- | The specs on Go, against the Postgres of ../docker-compose.test.yml, which has to be up.
main :: Effect Unit
main = launchAff_ (runSpec [ consoleReporter ] spec)

spec :: Spec Unit
spec = describe "Yoga.Postgres.OmIO" do
  it "reads rows with yoga-json" do
    plants <- inOmIO do
      { postgresConnection } <- ask
      OmIO.query @{ name :: String, height :: Int } (PG.SQL "SELECT name, height FROM plants ORDER BY height") [] postgresConnection
    plants `shouldEqual` [ { name: "Moss", height: 1 }, { name: "Fern", height: 40 } ]

  it "fails in the parseError channel when a row doesn't fit" do
    outcome <- outcomeOf (PostgresOmIO.query @{ name :: Int } (PG.SQL "SELECT name FROM plants") [] :: OmIO Garden (parseError :: MultipleErrors) _)
    case outcome of
      Left failure -> failure # (on (Proxy :: Proxy "parseError") (const (pure unit)) (const (fail "expected a parseError")))
      Right _ -> fail "expected a parseError"

  it "runs yoga-sql-types queries on the context's connection" do
    tall <- inOmIO (TypedOmIO.executeSql @_ @{ name :: String } tallerThan { height: 10 })
    tall `shouldEqual` [ { name: "Fern" } ]

  it "runs yoga-sql-types mutations" do
    planted <- inOmIO do
      _ <- TypedOmIO.executeMutation plant { name: "Oak", height: 900 }
      TypedOmIO.executeSqlOne @_ @{ height :: Int } heightOf { name: "Oak" }
    planted `shouldEqual` (Just { height: 900 })

  it "commits a transaction that returns" do
    counted <- inOmIO do
      _ <- PostgresOmIO.transaction \txn -> OmIO.txExecute (PG.SQL "DELETE FROM plants WHERE name = $1") [ PG.toPGValue "Moss" ] txn
      PostgresOmIO.query @{ name :: String } (PG.SQL "SELECT name FROM plants") []
    counted `shouldEqual` [ { name: "Fern" } ]

  it "rolls back a transaction that fails" do
    counted <- inOmIO do
      _ <- try $ PostgresOmIO.transaction \txn -> do
        _ <- OmIO.txExecute (PG.SQL "DELETE FROM plants") [] txn
        throwError (inj (Proxy :: Proxy "uprooted") unit)
      PostgresOmIO.query @{ name :: String } (PG.SQL "SELECT name FROM plants ORDER BY name") []
    counted `shouldEqual` [ { name: "Fern" }, { name: "Moss" } ]

type Garden = { postgresConnection :: PG.Connection }

tallerThan :: SQLQuery (height :: Int)
tallerThan = sql $ "SELECT name FROM plants WHERE height > " ^ int @"height"

plant :: SQLQuery (name :: String, height :: Int)
plant = sql $ "INSERT INTO plants (name, height) VALUES (" ^ str @"name" ^ ", " ^ int @"height" ^ ")"

heightOf :: SQLQuery (name :: String)
heightOf = sql $ "SELECT height FROM plants WHERE name = " ^ str @"name"

-- | What the action returns, against a fresh plants table holding Moss and Fern. A failure
-- | fails the spec.
inOmIO :: forall err a. OmIO Garden err a -> Aff a
inOmIO action = outcomeOf action >>= either (\_ -> throwError (error "the OmIO action failed")) pure

outcomeOf :: forall err a. OmIO Garden err a -> Aff (Either (Variant (exception :: Error | err)) a)
outcomeOf action = toAff do
  conn <- garden
  outcome <- runOmIO { postgresConnection: conn } action
  PGIO.end conn
  pure outcome

garden :: IO PG.Connection
garden = do
  conn <- PGIO.postgres
    { host: PG.PostgresHost "localhost"
    , port: PG.PostgresPort 5433
    , database: PG.PostgresDatabase "test_playground"
    , username: PG.PostgresUsername "postgres"
    , password: PG.PostgresPassword "postgres"
    }
  _ <- PGIO.executeSimple (PG.SQL "DROP TABLE IF EXISTS plants") conn
  _ <- PGIO.executeSimple (PG.SQL "CREATE TABLE plants (name TEXT PRIMARY KEY, height INTEGER NOT NULL)") conn
  _ <- PGIO.execute (PG.SQL "INSERT INTO plants (name, height) VALUES ($1, 1), ($2, 40)") (PG.params [ "Moss", "Fern" ]) conn
  pure conn
