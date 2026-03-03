module Test.SchemaQ where

import Prelude

import Control.Monad.Error.Class (throwError)
import Control.Monad.Except (throwError) as Except
import Data.Array as Array
import Data.Maybe (Maybe(..))
import JS.BigInt as BigInt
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
import Yoga.Postgres.Schema (class PGTypeName, AutoIncrement, Default, ForeignKey, PrimaryKey, References, Table, TimestampTZ, Unique, WithCTEs, andCTE, cte, createTableDDL, delete, except_, from, fromCTE, groupBy, having, innerJoin, innerJoinAs, insert, intersect, into, leftJoin, leftJoinAs, limit, offset, onConflict, onConflictDoNothing, orderBy, returning, returningAll, select, set, union, unionAll, update, where_, with_)

spec :: Spec Unit
spec = describe "Query builder" do

  -- ── SELECT ──────────────────────────────────────────────────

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

  it "skips rows with offset" $ withUsersTable do
    _ <- into usersTable # insert { name: "Alice", email: Email "a@t.com", role: Admin } # exec {}
    _ <- into usersTable # insert { name: "Bob", email: Email "b@t.com", role: User } # exec {}
    _ <- into usersTable # insert { name: "Carol", email: Email "c@t.com", role: Mod } # exec {}
    rows <- from usersTable # select @"name" # orderBy @"name" # limit @"10" # offset @"1" # run {}
    rows `shouldEqual` [ { name: "Bob" }, { name: "Carol" } ]

  it "groups results" $ withUsersTable do
    _ <- into usersTable # insert { name: "Alice", email: Email "a@t.com", role: Admin } # exec {}
    _ <- into usersTable # insert { name: "Bob", email: Email "b@t.com", role: User } # exec {}
    _ <- into usersTable # insert { name: "Carol", email: Email "c@t.com", role: User } # exec {}
    rows <- from usersTable # select @"role" # groupBy @"role" # orderBy @"role" # run {}
    rows `shouldEqual` [ { role: Admin }, { role: User } ]

  it "filters with HAVING after GROUP BY" $ withUsersTable do
    _ <- into usersTable # insert { name: "Alice", email: Email "a@t.com", role: Admin } # exec {}
    _ <- into usersTable # insert { name: "Bob", email: Email "b@t.com", role: User } # exec {}
    _ <- into usersTable # insert { name: "Carol", email: Email "c@t.com", role: User } # exec {}
    rows <- from usersTable
      # select @"role, COUNT(*) AS count"
      # groupBy @"role"
      # having @"COUNT(*) > $min"
      # orderBy @"role"
      # run { min: 1 }
    rows `shouldEqual` [ { role: User, count: BigInt.fromInt 2 } ]

  it "filters with a BETWEEN range" $ withUsersTable do
    _ <- into usersTable # insert { name: "Alice", email: Email "a@t.com", role: Admin } # exec {}
    _ <- into usersTable # insert { name: "Bob", email: Email "b@t.com", role: User } # exec {}
    _ <- into usersTable # insert { name: "Carol", email: Email "c@t.com", role: Mod } # exec {}
    rows <- from usersTable # select @"name" # where_ @"id BETWEEN $lo AND $hi" # orderBy @"id" # run { lo: 2, hi: 3 }
    rows `shouldEqual` [ { name: "Bob" }, { name: "Carol" } ]

  -- ── INSERT ──────────────────────────────────────────────────

  it "inserts a row and returns specific columns" $ withUsersTable do
    rows <- into usersTable # insert { name: "Alice", email: Email "a@t.com", role: Admin } # returning @"name" # run {}
    rows `shouldEqual` [ { name: "Alice" } ]

  it "inserts a row with default created_at and updated_at" $ withUsersTable do
    row <- into usersTable # insert { name: "Alice", email: Email "a@t.com", role: Admin } # returning @"created_at, updated_at" # runOne {}
    r <- shouldBeJust row
    r.created_at `shouldEqual` r.updated_at

  it "returns all columns with returningAll" $ withUsersTable do
    rows <- into usersTable # insert { name: "Alice", email: Email "a@t.com", role: Admin } # returningAll # run {}
    let row = Array.head rows
    r <- shouldBeJust row
    r.name `shouldEqual` "Alice"
    r.email `shouldEqual` Email "a@t.com"
    r.role `shouldEqual` Admin

  it "skips duplicate on ON CONFLICT DO NOTHING" $ withUsersTable do
    _ <- into usersTable # insert { name: "Alice", email: Email "a@t.com", role: Admin } # exec {}
    _ <- into usersTable # insert { name: "Alice2", email: Email "a@t.com", role: User } # onConflictDoNothing @"email" # exec {}
    rows <- from usersTable # select @"name" # run {}
    rows `shouldEqual` [ { name: "Alice" } ]

  it "upserts with ON CONFLICT DO UPDATE" $ withUsersTable do
    _ <- into usersTable # insert { name: "Alice", email: Email "a@t.com", role: Admin } # exec {}
    _ <- into usersTable # insert { name: "Alice2", email: Email "a@t.com", role: User }
      # onConflict @"email" @"DO UPDATE SET name = EXCLUDED.name"
      # exec {}
    rows <- from usersTable # select @"name" # run {}
    rows `shouldEqual` [ { name: "Alice2" } ]

  -- ── DELETE ──────────────────────────────────────────────────

  it "deletes with a condition and returns the deleted rows" $ withUsersTable do
    _ <- into usersTable # insert { name: "Alice", email: Email "a@t.com", role: Admin } # exec {}
    _ <- into usersTable # insert { name: "Bob", email: Email "b@t.com", role: User } # exec {}
    rows <- from usersTable # delete # where_ @"role = $role" # returning @"name" # run { role: Admin }
    rows `shouldEqual` [ { name: "Alice" } ]

  -- ── UPDATE ──────────────────────────────────────────────────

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

  -- ── SET OPERATIONS ──────────────────────────────────────────

  it "combines two queries with UNION" $ withUsersTable do
    _ <- into usersTable # insert { name: "Alice", email: Email "a@t.com", role: Admin } # exec {}
    _ <- into usersTable # insert { name: "Bob", email: Email "b@t.com", role: User } # exec {}
    _ <- into usersTable # insert { name: "Carol", email: Email "c@t.com", role: Mod } # exec {}
    rows <- from usersTable # select @"name" # where_ @"role = $a"
      # union (from usersTable # select @"name" # where_ @"role = $b")
      # run { a: Admin, b: Mod }
    Array.sort rows `shouldEqual` [ { name: "Alice" }, { name: "Carol" } ]

  it "combines with UNION ALL including duplicates" $ withUsersTable do
    _ <- into usersTable # insert { name: "Alice", email: Email "a@t.com", role: Admin } # exec {}
    _ <- into usersTable # insert { name: "Bob", email: Email "b@t.com", role: User } # exec {}
    rows <- from usersTable # select @"name" # where_ @"role = $r"
      # unionAll (from usersTable # select @"name" # where_ @"role = $r2")
      # run { r: Admin, r2: Admin }
    Array.sort rows `shouldEqual` [ { name: "Alice" }, { name: "Alice" } ]

  it "returns common rows with INTERSECT" $ withUsersTable do
    _ <- into usersTable # insert { name: "Alice", email: Email "a@t.com", role: Admin } # exec {}
    _ <- into usersTable # insert { name: "Bob", email: Email "b@t.com", role: User } # exec {}
    rows <- from usersTable # select @"name" # where_ @"role = $a"
      # intersect (from usersTable # select @"name" # where_ @"name = $n")
      # run { a: Admin, n: "Alice" }
    rows `shouldEqual` [ { name: "Alice" } ]

  it "excludes rows with EXCEPT" $ withUsersTable do
    _ <- into usersTable # insert { name: "Alice", email: Email "a@t.com", role: Admin } # exec {}
    _ <- into usersTable # insert { name: "Bob", email: Email "b@t.com", role: User } # exec {}
    _ <- into usersTable # insert { name: "Carol", email: Email "c@t.com", role: Mod } # exec {}
    rows <- (from usersTable # select @"name")
      `except_` (from usersTable # select @"name" # where_ @"role = $r")
      # run { r: User }
    Array.sort rows `shouldEqual` [ { name: "Alice" }, { name: "Carol" } ]

  -- ── JOINs ───────────────────────────────────────────────────

  it "inner joins posts to users" $ withUsersAndPostsTable do
    alice <- into usersTable # insert { name: "Alice", email: Email "a@t.com", role: Admin } # returning @"id" # runOne {}
    { id: aliceId } <- shouldBeJust alice
    _ <- into postsTable # insert { user_id: aliceId, title: "Hello" } # exec {}
    rows <- from usersTable
      # innerJoin @"test_om_users.id = test_om_posts.user_id" postsTable
      # select @"test_om_users.name, test_om_posts.title"
      # run {}
    rows `shouldEqual` [ { name: "Alice", title: "Hello" } ]

  it "inner join excludes users without posts" $ withUsersAndPostsTable do
    alice <- into usersTable # insert { name: "Alice", email: Email "a@t.com", role: Admin } # returning @"id" # runOne {}
    { id: aliceId } <- shouldBeJust alice
    _ <- into usersTable # insert { name: "Bob", email: Email "b@t.com", role: User } # exec {}
    _ <- into postsTable # insert { user_id: aliceId, title: "Hello" } # exec {}
    rows <- from usersTable
      # innerJoin @"test_om_users.id = test_om_posts.user_id" postsTable
      # select @"test_om_users.name"
      # run {}
    rows `shouldEqual` [ { name: "Alice" } ]

  it "left join includes users without posts as Nothing" $ withUsersAndPostsTable do
    alice <- into usersTable # insert { name: "Alice", email: Email "a@t.com", role: Admin } # returning @"id" # runOne {}
    { id: aliceId } <- shouldBeJust alice
    _ <- into usersTable # insert { name: "Bob", email: Email "b@t.com", role: User } # exec {}
    _ <- into postsTable # insert { user_id: aliceId, title: "Hello" } # exec {}
    rows <- from usersTable
      # leftJoin @"test_om_users.id = test_om_posts.user_id" postsTable
      # select @"test_om_users.name, test_om_posts.title"
      # orderBy @"test_om_users.name"
      # run {}
    rows `shouldEqual`
      [ { name: "Alice", title: Just "Hello" }
      , { name: "Bob", title: Nothing }
      ]

  it "inner join with alias" $ withUsersAndPostsTable do
    alice <- into usersTable # insert { name: "Alice", email: Email "a@t.com", role: Admin } # returning @"id" # runOne {}
    { id: aliceId } <- shouldBeJust alice
    _ <- into postsTable # insert { user_id: aliceId, title: "Hello" } # exec {}
    rows <- from usersTable
      # innerJoinAs @"p" @"test_om_users.id = p.user_id" postsTable
      # select @"test_om_users.name, p.title"
      # run {}
    rows `shouldEqual` [ { name: "Alice", title: "Hello" } ]

  it "left join with alias yields Nothing for unmatched" $ withUsersAndPostsTable do
    _ <- into usersTable # insert { name: "Alice", email: Email "a@t.com", role: Admin } # exec {}
    rows <- from usersTable
      # leftJoinAs @"p" @"test_om_users.id = p.user_id" postsTable
      # select @"test_om_users.name, p.title"
      # run {}
    rows `shouldEqual` [ { name: "Alice", title: Nothing } ]

  -- ── CTEs ────────────────────────────────────────────────────

  it "selects from a CTE" $ withUsersTable do
    _ <- into usersTable # insert { name: "Alice", email: Email "a@t.com", role: Admin } # exec {}
    _ <- into usersTable # insert { name: "Bob", email: Email "b@t.com", role: User } # exec {}
    let ctes = from usersTable # select @"name" # where_ @"role = $role" # cte @"active_users"
    rows <- with_ ctes
      (fromCTE @"active_users" ctes # select @"active_users.name")
      # run { role: Admin }
    rows `shouldEqual` [ { name: "Alice" } ]

  it "CTE can be further filtered in the main query" $ withUsersTable do
    _ <- into usersTable # insert { name: "Alice", email: Email "a@t.com", role: Admin } # exec {}
    _ <- into usersTable # insert { name: "Bob", email: Email "b@t.com", role: Admin } # exec {}
    let ctes = from usersTable # select @"name" # where_ @"role = $role" # cte @"admins"
    rows <- with_ ctes
      (fromCTE @"admins" ctes # select @"admins.name" # where_ @"admins.name = $name")
      # run { role: Admin, name: "Alice" }
    rows `shouldEqual` [ { name: "Alice" } ]

  it "two CTEs with andCTE" $ withUsersAndPostsTable do
    alice <- into usersTable # insert { name: "Alice", email: Email "a@t.com", role: Admin } # returning @"id" # runOne {}
    { id: aliceId } <- shouldBeJust alice
    _ <- into postsTable # insert { user_id: aliceId, title: "Hello" } # exec {}
    let adminsCTE = from usersTable # select @"name" # where_ @"role = $role" # cte @"admins"
    let ctes = andCTE @"posts" (from postsTable # select @"title") adminsCTE
    rows <- with_ ctes
      (fromCTE @"admins" ctes # select @"admins.name")
      # run { role: Admin }
    rows `shouldEqual` [ { name: "Alice" } ]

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

type PostsTable = Table "test_om_posts"
  ( id :: PrimaryKey (AutoIncrement Int)
  , user_id :: ForeignKey "test_om_users" References "id" Int
  , title :: String
  )

postsTable :: Proxy PostsTable
postsTable = Proxy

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

withUsersAndPostsTable :: TestOm -> Aff Unit
withUsersAndPostsTable test = do
  conn <- testConnection
  _ <- PG.executeSimple setupDDL conn
  Om.runOm { postgresConnection: conn }
    { exception: throwError
    , parseError: \errs -> throwError (Exception.error ("Parse error: " <> show errs))
    }
    test
  _ <- PG.executeSimple teardownDDL conn
  PG.end conn
  where
  teardownDDL = PG.SQL "DROP TABLE IF EXISTS test_om_posts CASCADE; DROP TABLE IF EXISTS test_om_users CASCADE"
  setupDDL = PG.SQL
    ( "DROP TABLE IF EXISTS test_om_posts CASCADE; "
        <> "DROP TABLE IF EXISTS test_om_users CASCADE; "
        <> createTableDDL @UsersTable
        <> "; "
        <> createTableDDL @PostsTable
    )
