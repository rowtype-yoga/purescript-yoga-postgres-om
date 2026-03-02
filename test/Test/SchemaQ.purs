module Test.SchemaQ where

import Prelude

import Control.Monad.Error.Class (throwError)
import Data.Array as Array
import Data.Maybe (Maybe(..))
import Effect.Aff (Aff)
import Effect.Class (liftEffect)
import Effect.Exception (error)
import Foreign (MultipleErrors)
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (shouldEqual)
import Type.Proxy (Proxy(..))
import Yoga.Om as Om
import Yoga.Postgres as PG
import Yoga.Postgres.ClientOm (run, runOne, create) as Q
import Yoga.Postgres.Schema (Table, PrimaryKey, AutoIncrement, Unique, Default, from, select, where_, orderBy, limit, groupBy, insert, delete, returning, returningAll, union)

-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
-- Test schema
-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

type UsersTable = Table "test_om_users"
  ( id :: PrimaryKey (AutoIncrement Int)
  , name :: String
  , email :: Unique String
  , active :: Default "true" Boolean
  , role :: String
  )

usersTable :: Proxy UsersTable
usersTable = Proxy

-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
-- Helpers
-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

testConnection :: Aff PG.Connection
testConnection =
  PG.postgres
    { host: PG.PostgresHost "localhost"
    , port: PG.PostgresPort 5433
    , database: PG.PostgresDatabase "test_playground"
    , username: PG.PostgresUsername "postgres"
    , password: PG.PostgresPassword "postgres"
    } # liftEffect

exec
  :: forall a
   . Om.Om { postgresConnection :: PG.Connection } (parseError :: MultipleErrors) a
  -> PG.Connection
  -> Aff a
exec om conn = Om.runOm { postgresConnection: conn }
  { exception: \e -> throwError e
  , parseError: \errs -> throwError (error ("Parse error: " <> show errs))
  }
  om

shouldBeJust :: forall a. Maybe a -> Aff a
shouldBeJust (Just a) = pure a
shouldBeJust Nothing = throwError $ error "Expected Just but got Nothing"

withUsersTable :: (PG.Connection -> Aff Unit) -> Aff Unit
withUsersTable test = do
  conn <- testConnection
  _ <- PG.executeSimple createDDL conn
  test conn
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
      role TEXT NOT NULL
    )"""

-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
-- Spec
-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

spec :: Spec Unit
spec = describe "Query builder" do

  it "selects columns with a WHERE clause" $ withUsersTable \conn -> do
    _ <- conn # exec do usersTable # Q.create { name: "Alice", email: "a@t.com", role: "admin" }
    _ <- conn # exec do usersTable # Q.create { name: "Bob", email: "b@t.com", role: "user" }
    rows <- conn # exec do Q.run { role: "admin" } (from usersTable # select @"name, email" # where_ @"role = $role")
    Array.length rows `shouldEqual` 1
    let
      r = case Array.head rows of
        Just x -> x
        Nothing -> { name: "", email: "" }
    r.name `shouldEqual` "Alice"

  it "orders and limits results" $ withUsersTable \conn -> do
    _ <- conn # exec do usersTable # Q.create { name: "Alice", email: "a@t.com", role: "admin" }
    _ <- conn # exec do usersTable # Q.create { name: "Bob", email: "b@t.com", role: "user" }
    _ <- conn # exec do usersTable # Q.create { name: "Carol", email: "c@t.com", role: "user" }
    rows <- conn # exec do Q.run {} (from usersTable # select @"name" # orderBy @"name" # limit @"2")
    Array.length rows `shouldEqual` 2
    (map _.name rows) `shouldEqual` [ "Alice", "Bob" ]

  it "groups results" $ withUsersTable \conn -> do
    _ <- conn # exec do usersTable # Q.create { name: "Alice", email: "a@t.com", role: "admin" }
    _ <- conn # exec do usersTable # Q.create { name: "Bob", email: "b@t.com", role: "user" }
    _ <- conn # exec do usersTable # Q.create { name: "Carol", email: "c@t.com", role: "user" }
    rows <- conn # exec do Q.run {} (from usersTable # select @"role" # groupBy @"role" # orderBy @"role")
    (map _.role rows) `shouldEqual` [ "admin", "user" ]

  it "filters with a BETWEEN range" $ withUsersTable \conn -> do
    _ <- conn # exec do usersTable # Q.create { name: "Alice", email: "a@t.com", role: "admin" }
    _ <- conn # exec do usersTable # Q.create { name: "Bob", email: "b@t.com", role: "user" }
    _ <- conn # exec do usersTable # Q.create { name: "Carol", email: "c@t.com", role: "mod" }
    rows <- conn # exec do Q.run { lo: 2, hi: 3 } (from usersTable # select @"name" # where_ @"id BETWEEN $lo AND $hi" # orderBy @"id")
    (map _.name rows) `shouldEqual` [ "Bob", "Carol" ]

  it "inserts a row and returns specific columns" $ withUsersTable \conn -> do
    row <- conn # exec do Q.runOne {} (from usersTable # insert { name: "Alice", email: "a@t.com", role: "admin" } # returning @"id, name")
    r <- shouldBeJust row
    r.name `shouldEqual` "Alice"
    (r.id > 0) `shouldEqual` true

  it "deletes with a condition and returns the deleted rows" $ withUsersTable \conn -> do
    _ <- conn # exec do usersTable # Q.create { name: "Alice", email: "a@t.com", role: "admin" }
    _ <- conn # exec do usersTable # Q.create { name: "Bob", email: "b@t.com", role: "user" }
    rows <- conn # exec do Q.run { role: "admin" } (from usersTable # delete # where_ @"role = $role" # returningAll)
    Array.length rows `shouldEqual` 1
    let
      r = case Array.head rows of
        Just x -> x
        Nothing -> { id: 0, name: "", email: "", active: false, role: "" }
    r.name `shouldEqual` "Alice"

  it "combines two queries with UNION" $ withUsersTable \conn -> do
    _ <- conn # exec do usersTable # Q.create { name: "Alice", email: "a@t.com", role: "admin" }
    _ <- conn # exec do usersTable # Q.create { name: "Bob", email: "b@t.com", role: "user" }
    _ <- conn # exec do usersTable # Q.create { name: "Carol", email: "c@t.com", role: "mod" }
    rows <- conn # exec do
      Q.run { a: "admin", b: "mod" }
        ( (from usersTable # select @"name" # where_ @"role = $a")
            `union`
              (from usersTable # select @"name" # where_ @"role = $b")
        )
    Array.sort (map _.name rows) `shouldEqual` [ "Alice", "Carol" ]
