module Test.SchemaQ where

import Prelude

import Control.Monad.Error.Class (throwError)
import Control.Monad.Except (throwError) as Except
import Data.Array as Array
import Data.Maybe (Maybe(..))
import Data.Newtype (class Newtype)
import Effect.Aff (Aff)
import Effect.Class (class MonadEffect, liftEffect)
import Effect.Exception as Exception
import Foreign (ForeignError(..), MultipleErrors)
import Test.Spec (Spec, describe, it)
import Type.Proxy (Proxy(..))
import Yoga.JSON (class ReadForeign, class WriteForeign, readImpl, writeImpl)
import Yoga.Om as Om
import Yoga.Postgres as PG
import Yoga.Postgres.ClientOm (run, runOne, exec)
import Yoga.Postgres.Schema (Table, PrimaryKey, AutoIncrement, Unique, Default, TimestampTZ, class PGTypeName, class CreateTableDDL, createTableDDL, from, into, update, select, where_, orderBy, limit, groupBy, insert, set, delete, returning, union)

spec :: Spec Unit
spec = describe "Query builder" do

  it "selects columns with a WHERE clause" $ withUsersTable do
    _ <- into usersTable # insert { name: "Alice", email: Email "a@t.com", role: Admin } # exec {}
    _ <- into usersTable # insert { name: "Bob", email: Email "b@t.com", role: User } # exec {}
    rows <- from usersTable
      # select @"name, email"
      # where_ @"role = $role"
      # run { role: Admin }
    rows `shouldEqual` [ { name: "Alice", email: Email "a@t.com" } ]

  it "orders and limits results" $ withUsersTable do
    _ <- into usersTable # insert { name: "Alice", email: Email "a@t.com", role: Admin } # exec {}
    _ <- into usersTable # insert { name: "Bob", email: Email "b@t.com", role: User } # exec {}
    _ <- into usersTable # insert { name: "Carol", email: Email "c@t.com", role: User } # exec {}
    rows <- from usersTable # select @"name" # orderBy @"name" # limit @"2" # run {}
    rows `shouldEqual` [ { name: "Alice" }, { name: "Bob" } ]

  it "groups results" $ withUsersTable do
    _ <- into usersTable # insert { name: "Alice", email: Email "a@t.com", role: Admin } # exec {}
    _ <- into usersTable # insert { name: "Bob", email: Email "b@t.com", role: User } # exec {}
    _ <- into usersTable # insert { name: "Carol", email: Email "c@t.com", role: User } # exec {}
    rows <- from usersTable # select @"role" # groupBy @"role" # orderBy @"role" # run {}
    rows `shouldEqual` [ { role: Admin }, { role: User } ]

  it "filters with a BETWEEN range" $ withUsersTable do
    _ <- into usersTable # insert { name: "Alice", email: Email "a@t.com", role: Admin } # exec {}
    _ <- into usersTable # insert { name: "Bob", email: Email "b@t.com", role: User } # exec {}
    _ <- into usersTable # insert { name: "Carol", email: Email "c@t.com", role: Mod } # exec {}
    rows <- from usersTable # select @"name" # where_ @"id BETWEEN $lo AND $hi" # orderBy @"id" # run { lo: 2, hi: 3 }
    rows `shouldEqual` [ { name: "Bob" }, { name: "Carol" } ]

  it "inserts a row and returns specific columns" $ withUsersTable do
    rows <- into usersTable # insert { name: "Alice", email: Email "a@t.com", role: Admin } # returning @"name" # run {}
    rows `shouldEqual` [ { name: "Alice" } ]

  it "inserts a row with default created_at and updated_at" $ withUsersTable do
    row <- into usersTable # insert { name: "Alice", email: Email "a@t.com", role: Admin } # returning @"created_at, updated_at" # runOne {}
    r <- shouldBeJust row
    r.created_at `shouldEqual` r.updated_at

  it "deletes with a condition and returns the deleted rows" $ withUsersTable do
    _ <- into usersTable # insert { name: "Alice", email: Email "a@t.com", role: Admin } # exec {}
    _ <- into usersTable # insert { name: "Bob", email: Email "b@t.com", role: User } # exec {}
    rows <- from usersTable # delete # where_ @"role = $role" # returning @"name" # run { role: Admin }
    rows `shouldEqual` [ { name: "Alice" } ]

  it "updates a row with SET and WHERE" $ withUsersTable do
    _ <- into usersTable # insert { name: "Alice", email: Email "a@t.com", role: Admin } # exec {}
    _ <- into usersTable # insert { name: "Bob", email: Email "b@t.com", role: User } # exec {}
    _ <- update usersTable # set { role: Mod } # where_ @"name = $name" # exec { name: "Bob" }
    rows <- from usersTable # select @"name, role" # orderBy @"name" # run {}
    rows `shouldEqual` [ { name: "Alice", role: Admin }, { name: "Bob", role: Mod } ]

  it "updates multiple columns" $ withUsersTable do
    _ <- into usersTable # insert { name: "Alice", email: Email "a@t.com", role: Admin } # exec {}
    _ <- update usersTable # set { name: "Alicia", role: Mod } # where_ @"email = $email" # exec { email: Email "a@t.com" }
    rows <- from usersTable # select @"name, role" # run {}
    rows `shouldEqual` [ { name: "Alicia", role: Mod } ]

  it "updates and returns the modified row" $ withUsersTable do
    _ <- into usersTable # insert { name: "Alice", email: Email "a@t.com", role: Admin } # exec {}
    rows <- update usersTable
      # set { role: Mod }
      # where_ @"email = $email"
      # returning @"name, role"
      # run { email: Email "a@t.com" }
    rows `shouldEqual` [ { name: "Alice", role: Mod } ]

  it "combines two queries with UNION" $ withUsersTable do
    _ <- into usersTable # insert { name: "Alice", email: Email "a@t.com", role: Admin } # exec {}
    _ <- into usersTable # insert { name: "Bob", email: Email "b@t.com", role: User } # exec {}
    _ <- into usersTable # insert { name: "Carol", email: Email "c@t.com", role: Mod } # exec {}
    rows <- from usersTable # select @"name" # where_ @"role = $a"
      # union (from usersTable # select @"name" # where_ @"role = $b")
      # run { a: Admin, b: Mod }
    Array.sort (rows <#> _.name) `shouldEqual` [ "Alice", "Carol" ]

-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
-- Test schema
-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

newtype Email = Email String

derive instance Newtype Email _
derive instance Eq Email
derive instance Ord Email
derive newtype instance Show Email
derive newtype instance ReadForeign Email
derive newtype instance WriteForeign Email

data Role = Admin | User | Mod

derive instance Eq Role
derive instance Ord Role

instance Show Role where
  show = roleToString

instance WriteForeign Role where
  writeImpl = roleToString >>> writeImpl

instance ReadForeign Role where
  readImpl f = do
    s :: String <- readImpl f
    case s of
      "admin" -> pure Admin
      "user" -> pure User
      "mod" -> pure Mod
      _ -> Except.throwError $ pure $ ForeignError $ "Unknown role: " <> s

roleToString :: Role -> String
roleToString = case _ of
  Admin -> "admin"
  User -> "user"
  Mod -> "mod"

instance PGTypeName Email where
  pgTypeName _ = "TEXT"

instance PGTypeName Role where
  pgTypeName _ = "TEXT"


type UsersTable = Table "test_om_users"
  ( id :: PrimaryKey (AutoIncrement Int)
  , name :: String
  , email :: Unique Email
  , active :: Default "true" Boolean
  , role :: Role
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
