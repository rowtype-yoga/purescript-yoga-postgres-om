module Test.SchemaQ where

import Prelude

import Control.Monad.Error.Class (throwError)
import Data.Array as Array
import Data.Maybe (Maybe(..))
import Effect.Aff (Aff)
import Effect.Class (class MonadEffect, liftEffect)
import Effect.Exception as Exception
import Foreign (MultipleErrors)
import Test.Spec (Spec, describe, it)
import Type.Proxy (Proxy(..))
import Yoga.Om as Om
import Yoga.Postgres as PG
import Yoga.Postgres.ClientOm (run, runOne, runExec)
import Data.DateTime (DateTime)
import Yoga.Postgres.Schema (Table, PrimaryKey, AutoIncrement, Unique, Default, DefaultExpr, from, into, select, where_, orderBy, limit, groupBy, insert, delete, returning, union)

spec :: Spec Unit
spec = describe "Query builder" do

  it "selects columns with a WHERE clause" $ withUsersTable do
    _ <- into usersTable # insert { name: "Alice", email: "a@t.com", role: "admin" } # runExec {}
    _ <- into usersTable # insert { name: "Bob", email: "b@t.com", role: "user" } # runExec {}
    rows <- from usersTable # select @"name, email" # where_ @"role = $role" # run { role: "admin" }
    Array.length rows `shouldEqual` 1
    let
      r = case Array.head rows of
        Just x -> x
        Nothing -> { name: "", email: "" }
    r.name `shouldEqual` "Alice"

  it "orders and limits results" $ withUsersTable do
    _ <- into usersTable # insert { name: "Alice", email: "a@t.com", role: "admin" } # runExec {}
    _ <- into usersTable # insert { name: "Bob", email: "b@t.com", role: "user" } # runExec {}
    _ <- into usersTable # insert { name: "Carol", email: "c@t.com", role: "user" } # runExec {}
    rows <- from usersTable # select @"name" # orderBy @"name" # limit @"2" # run {}
    Array.length rows `shouldEqual` 2
    (map _.name rows) `shouldEqual` [ "Alice", "Bob" ]

  it "groups results" $ withUsersTable do
    _ <- into usersTable # insert { name: "Alice", email: "a@t.com", role: "admin" } # runExec {}
    _ <- into usersTable # insert { name: "Bob", email: "b@t.com", role: "user" } # runExec {}
    _ <- into usersTable # insert { name: "Carol", email: "c@t.com", role: "user" } # runExec {}
    rows <- from usersTable # select @"role" # groupBy @"role" # orderBy @"role" # run {}
    (rows <#> _.role) `shouldEqual` [ "admin", "user" ]

  it "filters with a BETWEEN range" $ withUsersTable do
    _ <- into usersTable # insert { name: "Alice", email: "a@t.com", role: "admin" } # runExec {}
    _ <- into usersTable # insert { name: "Bob", email: "b@t.com", role: "user" } # runExec {}
    _ <- into usersTable # insert { name: "Carol", email: "c@t.com", role: "mod" } # runExec {}
    rows <- from usersTable # select @"name" # where_ @"id BETWEEN $lo AND $hi" # orderBy @"id" # run { lo: 2, hi: 3 }
    rows `shouldEqual` [ { name: "Bob" }, { name: "Carol" } ]

  it "inserts a row and returns specific columns" $ withUsersTable do
    row <- into usersTable # insert { name: "Alice", email: "a@t.com", role: "admin" } # returning @"id, name" # runOne {}
    r <- shouldBeJust row
    r.name `shouldEqual` "Alice"
    (r.id > 0) `shouldEqual` true

  it "inserts a row with default created_at and updated_at" $ withUsersTable do
    row <- into usersTable # insert { name: "Alice", email: "a@t.com", role: "admin" } # returning @"created_at, updated_at" # runOne {}
    r <- shouldBeJust row
    r.created_at `shouldEqual` (r.updated_at :: DateTime)

  it "deletes with a condition and returns the deleted rows" $ withUsersTable do
    _ <- into usersTable # insert { name: "Alice", email: "a@t.com", role: "admin" } # runExec {}
    _ <- into usersTable # insert { name: "Bob", email: "b@t.com", role: "user" } # runExec {}
    rows <- from usersTable # delete # where_ @"role = $role" # returning @"name" # run { role: "admin" }
    Array.length rows `shouldEqual` 1
    r <- shouldBeJust (Array.head rows)
    r.name `shouldEqual` "Alice"

  it "combines two queries with UNION" $ withUsersTable do
    _ <- into usersTable # insert { name: "Alice", email: "a@t.com", role: "admin" } # runExec {}
    _ <- into usersTable # insert { name: "Bob", email: "b@t.com", role: "user" } # runExec {}
    _ <- into usersTable # insert { name: "Carol", email: "c@t.com", role: "mod" } # runExec {}
    rows <-
      from usersTable # select @"name" # where_ @"role = $a"
        # union (from usersTable # select @"name" # where_ @"role = $b")
        # run { a: "admin", b: "mod" }
    Array.sort (rows <#> _.name) `shouldEqual` [ "Alice", "Carol" ]

-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
-- Test schema
-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

type UsersTable = Table "test_om_users"
  ( id :: PrimaryKey (AutoIncrement Int)
  , name :: String
  , email :: Unique String
  , active :: Default "true" Boolean
  , role :: String
  , created_at :: DefaultExpr "now()" DateTime
  , updated_at :: DefaultExpr "now()" DateTime
  )

usersTable :: Proxy UsersTable
usersTable = Proxy

-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
-- Helpers
-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

type TestOm = Om.Om { postgresConnection :: PG.Connection } (parseError :: MultipleErrors) Unit

shouldEqual :: forall m t. MonadEffect m => Show t => Eq t => t -> t -> m Unit
shouldEqual v1 v2 = when (v1 /= v2) $ liftEffect $ Exception.throwException $ Exception.error $ show v1 <> " ≠ " <> show v2

shouldBeJust :: forall m a. MonadEffect m => Maybe a -> m a
shouldBeJust (Just a) = pure a
shouldBeJust Nothing = liftEffect $ Exception.throwException $ Exception.error "Expected Just but got Nothing"

testConnection :: Aff PG.Connection
testConnection =
  PG.postgres
    { host: PG.PostgresHost "localhost"
    , port: PG.PostgresPort 5433
    , database: PG.PostgresDatabase "test_playground"
    , username: PG.PostgresUsername "postgres"
    , password: PG.PostgresPassword "postgres"
    } # liftEffect

withUsersTable :: TestOm -> Aff Unit
withUsersTable test = do
  conn <- testConnection
  _ <- PG.executeSimple createDDL conn
  Om.runOm { postgresConnection: conn }
    { exception: throwError
    , parseError: \errs -> throwError (Exception.error ("Parse error: " <> show errs))
    }
    test
  _ <- PG.executeSimple dropDDL conn
  PG.end conn
  where
  dropDDL = PG.SQL "DROP TABLE IF EXISTS test_om_users CASCADE"
  createDDL = PG.SQL
    """DROP TABLE IF EXISTS test_om_users CASCADE;
    CREATE TABLE test_om_users (
      id SERIAL PRIMARY KEY,
      name TEXT NOT NULL,
      email TEXT UNIQUE NOT NULL,
      active BOOLEAN DEFAULT true NOT NULL,
      role TEXT NOT NULL,
      created_at TIMESTAMPTZ DEFAULT now() NOT NULL,
      updated_at TIMESTAMPTZ DEFAULT now() NOT NULL
    )"""
