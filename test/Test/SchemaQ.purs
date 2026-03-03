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
import Yoga.Postgres.ClientOm (run, runOne, exec)
import Yoga.Postgres.Schema (Table, PrimaryKey, AutoIncrement, Unique, Default, TimestampTZ, class CreateTableDDL, createTableDDL, from, into, update, select, where_, orderBy, limit, groupBy, insert, set, delete, returning, union)

spec :: Spec Unit
spec = describe "Query builder" do

  it "selects columns with a WHERE clause" $ withUsersTable do
    _ <- into usersTable # insert { name: "Alice", email: "a@t.com", role: "admin" } # exec {}
    _ <- into usersTable # insert { name: "Bob", email: "b@t.com", role: "user" } # exec {}
    rows <- from usersTable
      # select @"name, email"
      # where_ @"role = $role"
      # run { role: "admin" }
    rows `shouldEqual` [ { name: "Alice", email: "a@t.com" } ]

  it "orders and limits results" $ withUsersTable do
    _ <- into usersTable # insert { name: "Alice", email: "a@t.com", role: "admin" } # exec {}
    _ <- into usersTable # insert { name: "Bob", email: "b@t.com", role: "user" } # exec {}
    _ <- into usersTable # insert { name: "Carol", email: "c@t.com", role: "user" } # exec {}
    rows <- from usersTable # select @"name" # orderBy @"name" # limit @"2" # run {}
    rows `shouldEqual` [ { name: "Alice" }, { name: "Bob" } ]

  it "groups results" $ withUsersTable do
    _ <- into usersTable # insert { name: "Alice", email: "a@t.com", role: "admin" } # exec {}
    _ <- into usersTable # insert { name: "Bob", email: "b@t.com", role: "user" } # exec {}
    _ <- into usersTable # insert { name: "Carol", email: "c@t.com", role: "user" } # exec {}
    rows <- from usersTable # select @"role" # groupBy @"role" # orderBy @"role" # run {}
    rows `shouldEqual` [ { role: "admin" }, { role: "user" } ]

  it "filters with a BETWEEN range" $ withUsersTable do
    _ <- into usersTable # insert { name: "Alice", email: "a@t.com", role: "admin" } # exec {}
    _ <- into usersTable # insert { name: "Bob", email: "b@t.com", role: "user" } # exec {}
    _ <- into usersTable # insert { name: "Carol", email: "c@t.com", role: "mod" } # exec {}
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
    r.created_at `shouldEqual` r.updated_at

  it "deletes with a condition and returns the deleted rows" $ withUsersTable do
    let insertUser u = into usersTable # insert u # exec {}
    insertUser { name: "Alice", email: "a@t.com", role: "admin" }
    insertUser { name: "Bob", email: "b@t.com", role: "user" }
    rows <- from usersTable # delete # where_ @"role = $role" # returning @"name" # run { role: "admin" }
    Array.length rows `shouldEqual` 1
    r <- Array.head rows # shouldBeJust
    r.name `shouldEqual` "Alice"

  it "updates a row with SET and WHERE" $ withUsersTable do
    _ <- into usersTable # insert { name: "Alice", email: "a@t.com", role: "admin" } # exec {}
    _ <- into usersTable # insert { name: "Bob", email: "b@t.com", role: "user" } # exec {}
    _ <- update usersTable # set { role: "mod" } # where_ @"name = $name" # exec { name: "Bob" }
    rows <- from usersTable # select @"name, role" # orderBy @"name" # run {}
    rows `shouldEqual` [ { name: "Alice", role: "admin" }, { name: "Bob", role: "mod" } ]

  it "updates multiple columns" $ withUsersTable do
    _ <- into usersTable # insert { name: "Alice", email: "a@t.com", role: "admin" } # exec {}
    _ <- update usersTable # set { name: "Alicia", role: "mod" } # where_ @"email = $email" # exec { email: "a@t.com" }
    row <- from usersTable # select @"name, role" # runOne {}
    r <- shouldBeJust row
    r `shouldEqual` { name: "Alicia", role: "mod" }

  it "updates and returns the modified row" $ withUsersTable do
    _ <- into usersTable # insert { name: "Alice", email: "a@t.com", role: "admin" } # exec {}
    row <- update usersTable # set { role: "mod" } # where_ @"email = $email" # returning @"name, role" # runOne { email: "a@t.com" }
    r <- shouldBeJust row
    r `shouldEqual` { name: "Alice", role: "mod" }

  it "combines two queries with UNION" $ withUsersTable do
    _ <- into usersTable # insert { name: "Alice", email: "a@t.com", role: "admin" } # exec {}
    _ <- into usersTable # insert { name: "Bob", email: "b@t.com", role: "user" } # exec {}
    _ <- into usersTable # insert { name: "Carol", email: "c@t.com", role: "mod" } # exec {}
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
  , created_at :: Default "now()" TimestampTZ
  , updated_at :: Default "now()" TimestampTZ
  )

usersTable :: Proxy UsersTable
usersTable = Proxy

-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
-- Helpers
-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

type TestOm = Om.Om { postgresConnection :: PG.Connection } (parseError :: MultipleErrors) Unit

shouldEqual :: forall m t. MonadEffect m => Show t => Eq t => t -> t -> m Unit
shouldEqual v1 v2 = liftEffect $ when (v1 /= v2) do
  Exception.throwException $ Exception.error $ show v1 <> " ≠ " <> show v2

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
  dropStr = "DROP TABLE IF EXISTS test_om_users CASCADE"
  dropDDL = PG.SQL dropStr
  createDDL = PG.SQL (dropStr <> "; " <> createTableDDL @UsersTable)
