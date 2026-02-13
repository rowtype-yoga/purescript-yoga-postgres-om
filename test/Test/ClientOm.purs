module Test.ClientOm where

import Prelude

import Control.Monad.Error.Class (throwError)
import Data.Array as Array
import Data.Maybe (Maybe(..), isNothing)
import Effect.Aff (Aff)
import Effect.Class (liftEffect)
import Effect.Exception (error)
import Foreign (MultipleErrors)
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (shouldEqual)
import Type.Function (type (#))
import Type.Proxy (Proxy(..))
import Yoga.Om as Om
import Yoga.Postgres as PG
import Yoga.Postgres.ClientOm as C
import Yoga.Postgres.Schema (Table, PrimaryKey, AutoIncrement, Unique, Default, DefaultExpr, ForeignKey, References, PGUUID)
import Yoga.Postgres.Schema as Schema

-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
-- Test schemas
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

type SettingsTable = Table "test_om_settings"
  ( key :: PrimaryKey String
  , value :: String
  )

settingsTable :: Proxy SettingsTable
settingsTable = Proxy

type UuidTable = Table "test_om_uuid_things"
  ( id :: PGUUID # PrimaryKey # DefaultExpr "gen_random_uuid()"
  , label :: String
  )

uuidTable :: Proxy UuidTable
uuidTable = Proxy

type PostsTable = Table "test_om_posts"
  ( id :: PrimaryKey (AutoIncrement Int)
  , title :: String
  , body :: String
  , user_id :: ForeignKey "test_om_users" References "id" Int
  )

postsTable :: Proxy PostsTable
postsTable = Proxy

type CommentsTable = Table "test_om_comments"
  ( id :: PrimaryKey (AutoIncrement Int)
  , text :: String
  , user_id :: ForeignKey "test_om_users" References "id" Int
  )

commentsTable :: Proxy CommentsTable
commentsTable = Proxy



-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
-- Helpers
-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

testConnection :: Aff PG.Connection
testConnection = PG.postgres
  { host: PG.PostgresHost "localhost"
  , port: PG.PostgresPort 5433
  , database: PG.PostgresDatabase "test_playground"
  , username: PG.PostgresUsername "postgres"
  , password: PG.PostgresPassword "postgres"
  } # liftEffect

run
  :: forall a
   . Om.Om { postgresConnection :: PG.Connection } (parseError :: MultipleErrors) a
  -> PG.Connection
  -> Aff a
run om conn = Om.runOm { postgresConnection: conn }
  { exception: \e -> throwError e
  , parseError: \errs -> throwError (error ("Parse error: " <> show errs))
  }
  om

runNoErr
  :: forall a
   . Om.Om { postgresConnection :: PG.Connection } () a
  -> PG.Connection
  -> Aff a
runNoErr om conn = Om.runOm { postgresConnection: conn }
  { exception: \e -> throwError e }
  om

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

withSettingsTable :: (PG.Connection -> Aff Unit) -> Aff Unit
withSettingsTable test = do
  conn <- testConnection
  _ <- PG.executeSimple createDDL conn
  test conn
  _ <- PG.executeSimple dropDDL conn
  PG.end conn
  where
  dropDDL = PG.SQL "DROP TABLE IF EXISTS test_om_settings CASCADE"
  createDDL = PG.SQL
    """DROP TABLE IF EXISTS test_om_settings CASCADE;
    CREATE TABLE test_om_settings (
      key TEXT PRIMARY KEY,
      value TEXT NOT NULL
    )"""

withUuidTable :: (PG.Connection -> Aff Unit) -> Aff Unit
withUuidTable test = do
  conn <- testConnection
  _ <- PG.executeSimple createDDL conn
  test conn
  _ <- PG.executeSimple dropDDL conn
  PG.end conn
  where
  dropDDL = PG.SQL "DROP TABLE IF EXISTS test_om_uuid_things CASCADE"
  createDDL = PG.SQL
    """DROP TABLE IF EXISTS test_om_uuid_things CASCADE;
    CREATE TABLE test_om_uuid_things (
      id UUID PRIMARY KEY DEFAULT gen_random_uuid(),
      label TEXT NOT NULL
    )"""

withPostsAndCommentsTable :: (PG.Connection -> Aff Unit) -> Aff Unit
withPostsAndCommentsTable test = do
  conn <- testConnection
  _ <- PG.executeSimple createDDL conn
  test conn
  _ <- PG.executeSimple (PG.SQL "DROP TABLE IF EXISTS test_om_comments CASCADE") conn
  _ <- PG.executeSimple (PG.SQL "DROP TABLE IF EXISTS test_om_posts CASCADE") conn
  _ <- PG.executeSimple (PG.SQL "DROP TABLE IF EXISTS test_om_users CASCADE") conn
  PG.end conn
  where
  createDDL = PG.SQL
    """DROP TABLE IF EXISTS test_om_comments CASCADE;
    DROP TABLE IF EXISTS test_om_posts CASCADE;
    DROP TABLE IF EXISTS test_om_users CASCADE;
    CREATE TABLE test_om_users (
      id SERIAL PRIMARY KEY,
      name TEXT NOT NULL,
      email TEXT UNIQUE NOT NULL,
      active BOOLEAN DEFAULT true NOT NULL,
      role TEXT NOT NULL
    );
    CREATE TABLE test_om_posts (
      id SERIAL PRIMARY KEY,
      title TEXT NOT NULL,
      body TEXT NOT NULL,
      user_id INTEGER NOT NULL REFERENCES test_om_users(id)
    );
    CREATE TABLE test_om_comments (
      id SERIAL PRIMARY KEY,
      text TEXT NOT NULL,
      user_id INTEGER NOT NULL REFERENCES test_om_users(id)
    )"""

shouldBeJust :: forall a. Maybe a -> Aff a
shouldBeJust (Just a) = pure a
shouldBeJust Nothing = throwError $ error "Expected Just but got Nothing"

withPostsTable :: (PG.Connection -> Aff Unit) -> Aff Unit
withPostsTable test = do
  conn <- testConnection
  _ <- PG.executeSimple createDDL conn
  test conn
  _ <- PG.executeSimple (PG.SQL "DROP TABLE IF EXISTS test_om_posts CASCADE") conn
  _ <- PG.executeSimple (PG.SQL "DROP TABLE IF EXISTS test_om_users CASCADE") conn
  PG.end conn
  where
  createDDL = PG.SQL
    """DROP TABLE IF EXISTS test_om_posts CASCADE;
    DROP TABLE IF EXISTS test_om_users CASCADE;
    CREATE TABLE test_om_users (
      id SERIAL PRIMARY KEY,
      name TEXT NOT NULL,
      email TEXT UNIQUE NOT NULL,
      active BOOLEAN DEFAULT true NOT NULL,
      role TEXT NOT NULL
    );
    CREATE TABLE test_om_posts (
      id SERIAL PRIMARY KEY,
      title TEXT NOT NULL,
      body TEXT NOT NULL,
      user_id INTEGER NOT NULL REFERENCES test_om_users(id)
    )"""

-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
-- Spec
-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

spec :: Spec Unit
spec = describe "ClientOm" do

  describe "findBy" do
    it "returns rows matching a column value" $ withUsersTable \conn -> do
      _ <- run (C.create { name: "Alice", email: "a@t.com", role: "admin" } usersTable) conn
      _ <- run (C.create { name: "Bob", email: "b@t.com", role: "admin" } usersTable) conn
      _ <- run (C.create { name: "Carol", email: "c@t.com", role: "user" } usersTable) conn
      admins <- run (C.findBy @"role" "admin" usersTable) conn
      Array.length admins `shouldEqual` 2

  describe "findOneBy" do
    it "returns Just for matching row, Nothing for missing" $ withUsersTable \conn -> do
      _ <- run (C.create { name: "Alice", email: "a@t.com", role: "admin" } usersTable) conn
      found <- run (C.findOneBy @"email" "a@t.com" usersTable) conn
      user <- shouldBeJust found
      user.name `shouldEqual` "Alice"
      missing <- run (C.findOneBy @"email" "nobody@t.com" usersTable) conn
      isNothing missing `shouldEqual` true

  describe "findAllWhere" do
    it "returns rows matching multiple column conditions" $ withUsersTable \conn -> do
      _ <- run (C.create { name: "Alice", email: "a@t.com", role: "admin" } usersTable) conn
      _ <- run (C.create { name: "Bob", email: "b@t.com", role: "admin" } usersTable) conn
      _ <- run (C.create { name: "Carol", email: "c@t.com", role: "user" } usersTable) conn
      alices <- run (C.findAllWhere { name: "Alice", role: "admin" } usersTable) conn
      Array.length alices `shouldEqual` 1
      alice <- shouldBeJust (Array.head alices)
      alice.email `shouldEqual` "a@t.com"

  describe "findOneWhere" do
    it "returns Just/Nothing for multi-column conditions" $ withUsersTable \conn -> do
      _ <- run (C.create { name: "Alice", email: "a@t.com", role: "admin" } usersTable) conn
      found <- run (C.findOneWhere { name: "Alice", role: "admin" } usersTable) conn
      user <- shouldBeJust found
      user.email `shouldEqual` "a@t.com"
      missing <- run (C.findOneWhere { name: "Alice", role: "user" } usersTable) conn
      isNothing missing `shouldEqual` true

  describe "count" do
    it "counts all rows in a table" $ withUsersTable \conn -> do
      n0 <- runNoErr (C.count usersTable) conn
      n0 `shouldEqual` 0
      _ <- run (C.create { name: "Alice", email: "a@t.com", role: "admin" } usersTable) conn
      _ <- run (C.create { name: "Bob", email: "b@t.com", role: "user" } usersTable) conn
      n2 <- runNoErr (C.count usersTable) conn
      n2 `shouldEqual` 2

  describe "countWhere" do
    it "counts rows matching conditions" $ withUsersTable \conn -> do
      _ <- run (C.create { name: "Alice", email: "a@t.com", role: "admin" } usersTable) conn
      _ <- run (C.create { name: "Bob", email: "b@t.com", role: "user" } usersTable) conn
      _ <- run (C.create { name: "Carol", email: "c@t.com", role: "admin" } usersTable) conn
      n <- runNoErr (C.countWhere { role: "admin" } usersTable) conn
      n `shouldEqual` 2

  describe "exists" do
    it "checks existence by primary key" $ withUsersTable \conn -> do
      created <- run (C.create { name: "Alice", email: "a@t.com", role: "admin" } usersTable) conn
      user <- shouldBeJust created
      yes <- runNoErr (C.exists user.id usersTable) conn
      yes `shouldEqual` true
      no <- runNoErr (C.exists 99999 usersTable) conn
      no `shouldEqual` false

  describe "existsWhere" do
    it "checks existence by multiple conditions" $ withUsersTable \conn -> do
      _ <- run (C.create { name: "Alice", email: "a@t.com", role: "admin" } usersTable) conn
      _ <- run (C.create { name: "Bob", email: "b@t.com", role: "user" } usersTable) conn
      yes <- runNoErr (C.existsWhere { name: "Alice", role: "admin" } usersTable) conn
      yes `shouldEqual` true
      no <- runNoErr (C.existsWhere { name: "Alice", role: "user" } usersTable) conn
      no `shouldEqual` false

  describe "createMany" do
    it "bulk inserts records and handles empty arrays" $ withUsersTable \conn -> do
      let noUsers = [] :: Array { name :: String, email :: String, role :: String }
      empty <- run (C.createMany noUsers usersTable) conn
      Array.length empty `shouldEqual` 0
      users <- run (C.createMany
        [ { name: "Alice", email: "a@t.com", role: "admin" }
        , { name: "Bob", email: "b@t.com", role: "user" }
        , { name: "Carol", email: "c@t.com", role: "user" }
        ] usersTable) conn
      Array.length users `shouldEqual` 3
      n <- runNoErr (C.count usersTable) conn
      n `shouldEqual` 3

  describe "upsert" do
    it "inserts or updates on primary key conflict" $ withSettingsTable \conn -> do
      inserted <- run (C.upsert { key: "theme", value: "dark" } settingsTable) conn
      r1 <- shouldBeJust inserted
      r1.value `shouldEqual` "dark"
      updated <- run (C.upsert { key: "theme", value: "light" } settingsTable) conn
      r2 <- shouldBeJust updated
      r2.value `shouldEqual` "light"
      n <- runNoErr (C.count settingsTable) conn
      n `shouldEqual` 1

  describe "deleteAll" do
    it "deletes all rows and returns count" $ withUsersTable \conn -> do
      _ <- run (C.create { name: "Alice", email: "a@t.com", role: "admin" } usersTable) conn
      _ <- run (C.create { name: "Bob", email: "b@t.com", role: "user" } usersTable) conn
      deleted <- runNoErr (C.deleteAll usersTable) conn
      deleted `shouldEqual` 2
      n <- runNoErr (C.count usersTable) conn
      n `shouldEqual` 0

  describe "deleteWhere" do
    it "deletes rows matching conditions and returns count" $ withUsersTable \conn -> do
      _ <- run (C.create { name: "Alice", email: "a@t.com", role: "admin" } usersTable) conn
      _ <- run (C.create { name: "Bob", email: "b@t.com", role: "user" } usersTable) conn
      _ <- run (C.create { name: "Carol", email: "c@t.com", role: "user" } usersTable) conn
      deleted <- runNoErr (C.deleteWhere { role: "user" } usersTable) conn
      deleted `shouldEqual` 2
      remaining <- runNoErr (C.count usersTable) conn
      remaining `shouldEqual` 1

  describe "updateWhere" do
    it "updates rows matching conditions and returns updated rows" $ withUsersTable \conn -> do
      _ <- run (C.create { name: "Alice", email: "a@t.com", role: "admin" } usersTable) conn
      _ <- run (C.create { name: "Bob", email: "b@t.com", role: "user" } usersTable) conn
      _ <- run (C.create { name: "Carol", email: "c@t.com", role: "user" } usersTable) conn
      updated <- run (C.updateWhere { role: "user" } { role: "member" } usersTable) conn
      Array.length updated `shouldEqual` 2
      members <- run (C.findBy @"role" "member" usersTable) conn
      Array.length members `shouldEqual` 2

  describe "createIfNotExists" do
    it "inserts new row or returns Nothing on conflict" $ withSettingsTable \conn -> do
      inserted <- run (C.createIfNotExists { key: "theme", value: "dark" } settingsTable) conn
      r1 <- shouldBeJust inserted
      r1.value `shouldEqual` "dark"
      skipped <- run (C.createIfNotExists { key: "theme", value: "light" } settingsTable) conn
      isNothing skipped `shouldEqual` true
      found <- run (C.findOneBy @"key" "theme" settingsTable) conn
      existing <- shouldBeJust found
      existing.value `shouldEqual` "dark"

  describe "upsertMany" do
    it "bulk upserts with ON CONFLICT DO UPDATE" $ withSettingsTable \conn -> do
      _ <- run (C.upsertMany
        [ { key: "theme", value: "dark" }
        , { key: "lang", value: "en" }
        ] settingsTable) conn
      n1 <- runNoErr (C.count settingsTable) conn
      n1 `shouldEqual` 2
      updated <- run (C.upsertMany
        [ { key: "theme", value: "light" }
        , { key: "lang", value: "de" }
        , { key: "tz", value: "UTC" }
        ] settingsTable) conn
      Array.length updated `shouldEqual` 3
      n2 <- runNoErr (C.count settingsTable) conn
      n2 `shouldEqual` 3
      found <- run (C.findOneBy @"key" "theme" settingsTable) conn
      setting <- shouldBeJust found
      setting.value `shouldEqual` "light"

  describe "findByIdIn" do
    it "finds rows by array of primary keys" $ withUsersTable \conn -> do
      created1 <- run (C.create { name: "Alice", email: "a@t.com", role: "admin" } usersTable) conn
      u1 <- shouldBeJust created1
      created2 <- run (C.create { name: "Bob", email: "b@t.com", role: "user" } usersTable) conn
      u2 <- shouldBeJust created2
      _ <- run (C.create { name: "Carol", email: "c@t.com", role: "user" } usersTable) conn
      found <- run (C.findByIdIn [ u1.id, u2.id ] usersTable) conn
      Array.length found `shouldEqual` 2
      empty <- run (C.findByIdIn ([] :: Array Int) usersTable) conn
      Array.length empty `shouldEqual` 0

  describe "cursor pagination" do
    it "findFirst returns first page with hasMore" $ withUsersTable \conn -> do
      _ <- run (C.createMany
        [ { name: "Alice", email: "a@t.com", role: "admin" }
        , { name: "Bob", email: "b@t.com", role: "user" }
        , { name: "Carol", email: "c@t.com", role: "user" }
        , { name: "Dave", email: "d@t.com", role: "user" }
        , { name: "Eve", email: "e@t.com", role: "admin" }
        ] usersTable) conn
      page1 <- run (C.findFirst @"id" 2 usersTable) conn
      Array.length page1.items `shouldEqual` 2
      page1.hasMore `shouldEqual` true

    it "findAfter paginates forward through all pages" $ withUsersTable \conn -> do
      _ <- run (C.createMany
        [ { name: "Alice", email: "a@t.com", role: "admin" }
        , { name: "Bob", email: "b@t.com", role: "user" }
        , { name: "Carol", email: "c@t.com", role: "user" }
        , { name: "Dave", email: "d@t.com", role: "user" }
        , { name: "Eve", email: "e@t.com", role: "admin" }
        ] usersTable) conn
      page1 <- run (C.findFirst @"id" 2 usersTable) conn
      let lastId = case Array.last page1.items of
            Just u -> u.id
            Nothing -> 0
      page2 <- run (C.findAfter @"id" lastId 2 usersTable) conn
      Array.length page2.items `shouldEqual` 2
      page2.hasMore `shouldEqual` true
      let lastId2 = case Array.last page2.items of
            Just u -> u.id
            Nothing -> 0
      page3 <- run (C.findAfter @"id" lastId2 2 usersTable) conn
      Array.length page3.items `shouldEqual` 1
      page3.hasMore `shouldEqual` false

    it "findBefore paginates backward" $ withUsersTable \conn -> do
      _ <- run (C.createMany
        [ { name: "Alice", email: "a@t.com", role: "admin" }
        , { name: "Bob", email: "b@t.com", role: "user" }
        , { name: "Carol", email: "c@t.com", role: "user" }
        , { name: "Dave", email: "d@t.com", role: "user" }
        , { name: "Eve", email: "e@t.com", role: "admin" }
        ] usersTable) conn
      all <- run (C.findAll usersTable) conn
      let lastUser = case Array.last all of
            Just u -> u
            Nothing -> { id: 0, name: "", email: "", active: true, role: "" }
      page <- run (C.findBefore @"id" lastUser.id 2 usersTable) conn
      Array.length page.items `shouldEqual` 2
      page.hasMore `shouldEqual` true

    it "findAfterWhere paginates with conditions" $ withUsersTable \conn -> do
      _ <- run (C.createMany
        [ { name: "Alice", email: "a@t.com", role: "admin" }
        , { name: "Bob", email: "b@t.com", role: "user" }
        , { name: "Carol", email: "c@t.com", role: "user" }
        , { name: "Dave", email: "d@t.com", role: "user" }
        , { name: "Eve", email: "e@t.com", role: "admin" }
        ] usersTable) conn
      page1 <- run (C.findFirstWhere @"id" { role: "user" } 2 usersTable) conn
      Array.length page1.items `shouldEqual` 2
      page1.hasMore `shouldEqual` true
      let lastId = case Array.last page1.items of
            Just u -> u.id
            Nothing -> 0
      page2 <- run (C.findAfterWhere @"id" { role: "user" } lastId 2 usersTable) conn
      Array.length page2.items `shouldEqual` 1
      page2.hasMore `shouldEqual` false

  describe "newtypes" do
    it "PGUUID round-trip: create, findById, findBy, findOneBy, exists" $ withUuidTable \conn -> do
      created <- run (C.create { label: "first" } uuidTable) conn
      row <- shouldBeJust created
      row.label `shouldEqual` "first"
      found <- run (C.findById row.id uuidTable) conn
      r2 <- shouldBeJust found
      r2.label `shouldEqual` "first"
      byCol <- run (C.findBy @"label" "first" uuidTable) conn
      Array.length byCol `shouldEqual` 1
      byId <- run (C.findOneBy @"id" row.id uuidTable) conn
      r3 <- shouldBeJust byId
      r3.label `shouldEqual` "first"
      yes <- runNoErr (C.exists row.id uuidTable) conn
      yes `shouldEqual` true

  describe "WHERE operators" do
    it "gt, gte, lt, lte filter by comparison" $ withUsersTable \conn -> do
      _ <- run (C.createMany
        [ { name: "Alice", email: "a@t.com", role: "admin" }
        , { name: "Bob", email: "b@t.com", role: "user" }
        , { name: "Carol", email: "c@t.com", role: "user" }
        ] usersTable) conn
      all <- run (C.findAll usersTable) conn
      let id1 = case Array.head all of
            Just u -> u.id
            Nothing -> 0
      gtRows <- run (C.findAllWhere { id: C.gt id1 } usersTable) conn
      Array.length gtRows `shouldEqual` 2
      gteRows <- run (C.findAllWhere { id: C.gte id1 } usersTable) conn
      Array.length gteRows `shouldEqual` 3
      ltRows <- run (C.findAllWhere { id: C.lt (id1 + 3) } usersTable) conn
      Array.length ltRows `shouldEqual` 3
      lteRows <- run (C.findAllWhere { id: C.lte id1 } usersTable) conn
      Array.length lteRows `shouldEqual` 1

    it "ne filters out matching rows" $ withUsersTable \conn -> do
      _ <- run (C.createMany
        [ { name: "Alice", email: "a@t.com", role: "admin" }
        , { name: "Bob", email: "b@t.com", role: "user" }
        , { name: "Carol", email: "c@t.com", role: "user" }
        ] usersTable) conn
      rows <- run (C.findAllWhere { role: C.ne "admin" } usersTable) conn
      Array.length rows `shouldEqual` 2

    it "like_ and ilike match patterns" $ withUsersTable \conn -> do
      _ <- run (C.createMany
        [ { name: "Alice", email: "a@t.com", role: "admin" }
        , { name: "Bob", email: "b@t.com", role: "user" }
        , { name: "Carol", email: "c@t.com", role: "user" }
        ] usersTable) conn
      likeRows <- run (C.findAllWhere { name: C.like_ "A%" } usersTable) conn
      Array.length likeRows `shouldEqual` 1
      ilikeRows <- run (C.findAllWhere { name: C.ilike "a%" } usersTable) conn
      Array.length ilikeRows `shouldEqual` 1

    it "inArray matches values in list" $ withUsersTable \conn -> do
      _ <- run (C.createMany
        [ { name: "Alice", email: "a@t.com", role: "admin" }
        , { name: "Bob", email: "b@t.com", role: "user" }
        , { name: "Carol", email: "c@t.com", role: "mod" }
        ] usersTable) conn
      rows <- run (C.findAllWhere { role: C.inArray ["admin", "mod"] } usersTable) conn
      Array.length rows `shouldEqual` 2

    it "or_ combines conditions" $ withUsersTable \conn -> do
      _ <- run (C.createMany
        [ { name: "Alice", email: "a@t.com", role: "admin" }
        , { name: "Bob", email: "b@t.com", role: "user" }
        , { name: "Carol", email: "c@t.com", role: "mod" }
        ] usersTable) conn
      rows <- run (C.findAllWhere { role: C.or_ (C.eq_ "admin") (C.eq_ "mod") } usersTable) conn
      Array.length rows `shouldEqual` 2

    it "not_ negates conditions" $ withUsersTable \conn -> do
      _ <- run (C.createMany
        [ { name: "Alice", email: "a@t.com", role: "admin" }
        , { name: "Bob", email: "b@t.com", role: "user" }
        , { name: "Carol", email: "c@t.com", role: "user" }
        ] usersTable) conn
      rows <- run (C.findAllWhere { role: C.not_ (C.eq_ "admin") } usersTable) conn
      Array.length rows `shouldEqual` 2

    it "operators compose with countWhere and deleteWhere" $ withUsersTable \conn -> do
      _ <- run (C.createMany
        [ { name: "Alice", email: "a@t.com", role: "admin" }
        , { name: "Bob", email: "b@t.com", role: "user" }
        , { name: "Carol", email: "c@t.com", role: "user" }
        ] usersTable) conn
      n <- runNoErr (C.countWhere { role: C.ne "admin" } usersTable) conn
      n `shouldEqual` 2
      deleted <- runNoErr (C.deleteWhere { role: C.ne "admin" } usersTable) conn
      deleted `shouldEqual` 2

  describe "ordering" do
    it "findOrdered sorts results" $ withUsersTable \conn -> do
      _ <- run (C.createMany
        [ { name: "Carol", email: "c@t.com", role: "user" }
        , { name: "Alice", email: "a@t.com", role: "admin" }
        , { name: "Bob", email: "b@t.com", role: "user" }
        ] usersTable) conn
      asc <- run (C.findOrdered @"name" C.Asc usersTable) conn
      (map _.name asc) `shouldEqual` ["Alice", "Bob", "Carol"]
      desc <- run (C.findOrdered @"name" C.Desc usersTable) conn
      (map _.name desc) `shouldEqual` ["Carol", "Bob", "Alice"]

    it "findWhereOrdered filters and sorts" $ withUsersTable \conn -> do
      _ <- run (C.createMany
        [ { name: "Carol", email: "c@t.com", role: "user" }
        , { name: "Alice", email: "a@t.com", role: "admin" }
        , { name: "Bob", email: "b@t.com", role: "user" }
        ] usersTable) conn
      rows <- run (C.findWhereOrdered @"name" { role: "user" } C.Asc usersTable) conn
      (map _.name rows) `shouldEqual` ["Bob", "Carol"]

    it "findWhereLimited paginates with offset" $ withUsersTable \conn -> do
      _ <- run (C.createMany
        [ { name: "Alice", email: "a@t.com", role: "user" }
        , { name: "Bob", email: "b@t.com", role: "user" }
        , { name: "Carol", email: "c@t.com", role: "user" }
        , { name: "Dave", email: "d@t.com", role: "user" }
        ] usersTable) conn
      page1 <- run (C.findWhereLimited @"name" { role: "user" } C.Asc { limit: 2, offset: 0 } usersTable) conn
      (map _.name page1) `shouldEqual` ["Alice", "Bob"]
      page2 <- run (C.findWhereLimited @"name" { role: "user" } C.Asc { limit: 2, offset: 2 } usersTable) conn
      (map _.name page2) `shouldEqual` ["Carol", "Dave"]

  describe "aggregations" do
    it "sumOf sums a numeric column" $ withUsersTable \conn -> do
      _ <- run (C.createMany
        [ { name: "Alice", email: "a@t.com", role: "admin" }
        , { name: "Bob", email: "b@t.com", role: "user" }
        , { name: "Carol", email: "c@t.com", role: "user" }
        ] usersTable) conn
      total <- runNoErr (C.sumOf @"id" usersTable) conn
      (total > 0.0) `shouldEqual` true
      emptySum <- runNoErr (C.sumOfWhere @"id" { role: "nobody" } usersTable) conn
      emptySum `shouldEqual` 0.0

    it "avgOf averages a numeric column" $ withUsersTable \conn -> do
      _ <- run (C.createMany
        [ { name: "Alice", email: "a@t.com", role: "admin" }
        , { name: "Bob", email: "b@t.com", role: "user" }
        ] usersTable) conn
      avg <- runNoErr (C.avgOf @"id" usersTable) conn
      isNothing avg `shouldEqual` false
      emptyAvg <- runNoErr (C.avgOfWhere @"id" { role: "nobody" } usersTable) conn
      isNothing emptyAvg `shouldEqual` true

    it "minOf and maxOf find extremes" $ withUsersTable \conn -> do
      _ <- run (C.createMany
        [ { name: "Alice", email: "a@t.com", role: "admin" }
        , { name: "Bob", email: "b@t.com", role: "user" }
        , { name: "Carol", email: "c@t.com", role: "user" }
        ] usersTable) conn
      minName <- run (C.minOf @"name" usersTable) conn
      minName `shouldEqual` (Just "Alice")
      maxName <- run (C.maxOf @"name" usersTable) conn
      maxName `shouldEqual` (Just "Carol")
      noMin <- run (C.minOfWhere @"name" { role: "nobody" } usersTable) conn
      isNothing noMin `shouldEqual` true

  describe "distinct" do
    it "findDistinct returns unique column values" $ withUsersTable \conn -> do
      _ <- run (C.createMany
        [ { name: "Alice", email: "a@t.com", role: "admin" }
        , { name: "Bob", email: "b@t.com", role: "user" }
        , { name: "Carol", email: "c@t.com", role: "user" }
        ] usersTable) conn
      roles <- run (C.findDistinct @"role" usersTable) conn
      Array.sort roles `shouldEqual` ["admin", "user"]

    it "findDistinctWhere with conditions" $ withUsersTable \conn -> do
      _ <- run (C.createMany
        [ { name: "Alice", email: "a@t.com", role: "admin" }
        , { name: "Bob", email: "b@t.com", role: "user" }
        , { name: "Carol", email: "c@t.com", role: "user" }
        ] usersTable) conn
      roles <- run (C.findDistinctWhere @"role" { active: true } usersTable) conn
      Array.sort roles `shouldEqual` ["admin", "user"]

  describe "deleteWhereReturning" do
    it "returns deleted rows" $ withUsersTable \conn -> do
      _ <- run (C.createMany
        [ { name: "Alice", email: "a@t.com", role: "admin" }
        , { name: "Bob", email: "b@t.com", role: "user" }
        , { name: "Carol", email: "c@t.com", role: "user" }
        ] usersTable) conn
      deleted <- run (C.deleteWhereReturning { role: "user" } usersTable) conn
      Array.length deleted `shouldEqual` 2
      Array.sort (map _.name deleted) `shouldEqual` ["Bob", "Carol"]
      remaining <- runNoErr (C.count usersTable) conn
      remaining `shouldEqual` 1

  describe "withTransaction" do
    it "commits on success" $ withUsersTable \conn -> do
      _ <- run (C.withTransaction do
        _ <- C.create { name: "Alice", email: "a@t.com", role: "admin" } usersTable
        _ <- C.create { name: "Bob", email: "b@t.com", role: "user" } usersTable
        pure unit
        ) conn
      n <- runNoErr (C.count usersTable) conn
      n `shouldEqual` 2
  describe "partial select" do
    it "selectFrom picks specific columns" $ withUsersTable \conn -> do
      _ <- run (C.create { name: "Alice", email: "a@t.com", role: "admin" } usersTable) conn
      _ <- run (C.create { name: "Bob", email: "b@t.com", role: "user" } usersTable) conn
      rows <- run (C.selectFrom @"name, email" usersTable) conn
      Array.length rows `shouldEqual` 2
      let first = case Array.head rows of
            Just r -> r
            Nothing -> { name: "", email: "" }
      first.name `shouldEqual` "Alice"
      first.email `shouldEqual` "a@t.com"

    it "selectOneFrom returns Maybe with picked columns" $ withUsersTable \conn -> do
      _ <- run (C.create { name: "Alice", email: "a@t.com", role: "admin" } usersTable) conn
      found <- run (C.selectOneFrom @"name, role" usersTable) conn
      r <- shouldBeJust found
      r.name `shouldEqual` "Alice"
      r.role `shouldEqual` "admin"

    it "selectFromWhere filters and picks columns" $ withUsersTable \conn -> do
      _ <- run (C.create { name: "Alice", email: "a@t.com", role: "admin" } usersTable) conn
      _ <- run (C.create { name: "Bob", email: "b@t.com", role: "user" } usersTable) conn
      _ <- run (C.create { name: "Carol", email: "c@t.com", role: "user" } usersTable) conn
      rows <- run (C.selectFromWhere @"name" { role: "user" } usersTable) conn
      Array.length rows `shouldEqual` 2
      Array.sort (map _.name rows) `shouldEqual` ["Bob", "Carol"]

    it "selectFromWhere works with operators" $ withUsersTable \conn -> do
      _ <- run (C.createMany
        [ { name: "Alice", email: "a@t.com", role: "admin" }
        , { name: "Bob", email: "b@t.com", role: "user" }
        , { name: "Carol", email: "c@t.com", role: "mod" }
        ] usersTable) conn
      rows <- run (C.selectFromWhere @"name" { role: C.ne "admin" } usersTable) conn
      Array.length rows `shouldEqual` 2

    it "selectOneFromWhere returns Maybe with conditions" $ withUsersTable \conn -> do
      _ <- run (C.create { name: "Alice", email: "a@t.com", role: "admin" } usersTable) conn
      _ <- run (C.create { name: "Bob", email: "b@t.com", role: "user" } usersTable) conn
      found <- run (C.selectOneFromWhere @"email" { name: "Bob" } usersTable) conn
      r <- shouldBeJust found
      r.email `shouldEqual` "b@t.com"
      missing <- run (C.selectOneFromWhere @"email" { name: "Nobody" } usersTable) conn
      isNothing missing `shouldEqual` true

  describe "query builder (Q)" do
    it "select with where" $ withUsersTable \conn -> do
      _ <- run (C.create { name: "Alice", email: "a@t.com", role: "admin" } usersTable) conn
      _ <- run (C.create { name: "Bob", email: "b@t.com", role: "user" } usersTable) conn
      rows <- run (C.run { role: "admin" } (Schema.from usersTable # Schema.select @"name, email" # Schema.where_ @"role = $role")) conn
      Array.length rows `shouldEqual` 1
      let r = case Array.head rows of
            Just x -> x
            Nothing -> { name: "", email: "" }
      r.name `shouldEqual` "Alice"

    it "order by and limit" $ withUsersTable \conn -> do
      _ <- run (C.create { name: "Alice", email: "a@t.com", role: "admin" } usersTable) conn
      _ <- run (C.create { name: "Bob", email: "b@t.com", role: "user" } usersTable) conn
      _ <- run (C.create { name: "Carol", email: "c@t.com", role: "user" } usersTable) conn
      rows <- run (C.run {} (Schema.from usersTable # Schema.select @"name" # Schema.orderBy @"name" # Schema.limit @"2")) conn
      Array.length rows `shouldEqual` 2
      (map _.name rows) `shouldEqual` ["Alice", "Bob"]

    it "group by" $ withUsersTable \conn -> do
      _ <- run (C.create { name: "Alice", email: "a@t.com", role: "admin" } usersTable) conn
      _ <- run (C.create { name: "Bob", email: "b@t.com", role: "user" } usersTable) conn
      _ <- run (C.create { name: "Carol", email: "c@t.com", role: "user" } usersTable) conn
      rows <- run (C.run {} (Schema.from usersTable # Schema.select @"role" # Schema.groupBy @"role" # Schema.orderBy @"role")) conn
      (map _.role rows) `shouldEqual` ["admin", "user"]

    it "between in where" $ withUsersTable \conn -> do
      _ <- run (C.create { name: "Alice", email: "a@t.com", role: "admin" } usersTable) conn
      _ <- run (C.create { name: "Bob", email: "b@t.com", role: "user" } usersTable) conn
      _ <- run (C.create { name: "Carol", email: "c@t.com", role: "mod" } usersTable) conn
      rows <- run (C.run { lo: 2, hi: 3 } (Schema.from usersTable # Schema.select @"name" # Schema.where_ @"id BETWEEN $lo AND $hi" # Schema.orderBy @"id")) conn
      (map _.name rows) `shouldEqual` ["Bob", "Carol"]

    it "insert with returning" $ withUsersTable \conn -> do
      row <- run (C.runOne {} (Schema.from usersTable # Schema.insert { name: "Alice", email: "a@t.com", role: "admin" } # Schema.returning @"id, name")) conn
      r <- shouldBeJust row
      r.name `shouldEqual` "Alice"
      (r.id > 0) `shouldEqual` true

    it "delete with returning" $ withUsersTable \conn -> do
      _ <- run (C.create { name: "Alice", email: "a@t.com", role: "admin" } usersTable) conn
      _ <- run (C.create { name: "Bob", email: "b@t.com", role: "user" } usersTable) conn
      rows <- run (C.run { role: "admin" } (Schema.from usersTable # Schema.delete # Schema.where_ @"role = $role" # Schema.returningAll)) conn
      Array.length rows `shouldEqual` 1
      let r = case Array.head rows of
            Just x -> x
            Nothing -> { id: 0, name: "", email: "", active: false, role: "" }
      r.name `shouldEqual` "Alice"

    it "union" $ withUsersTable \conn -> do
      _ <- run (C.create { name: "Alice", email: "a@t.com", role: "admin" } usersTable) conn
      _ <- run (C.create { name: "Bob", email: "b@t.com", role: "user" } usersTable) conn
      _ <- run (C.create { name: "Carol", email: "c@t.com", role: "mod" } usersTable) conn
      rows <- run (C.run { a: "admin", b: "mod" }
        ( (Schema.from usersTable # Schema.select @"name" # Schema.where_ @"role = $a")
          `Schema.union`
          (Schema.from usersTable # Schema.select @"name" # Schema.where_ @"role = $b")
        )) conn
      Array.sort (map _.name rows) `shouldEqual` ["Alice", "Carol"]

  describe "joins (ORMy)" do
    it "findWith joins child to parent" $ withPostsTable \conn -> do
      _ <- run (C.create { name: "Alice", email: "a@t.com", role: "admin" } usersTable) conn
      _ <- run (C.create { name: "Bob", email: "b@t.com", role: "user" } usersTable) conn
      _ <- run (C.create { title: "First Post", body: "Hello", user_id: 1 } postsTable) conn
      _ <- run (C.create { title: "Second Post", body: "World", user_id: 1 } postsTable) conn
      _ <- run (C.create { title: "Bob's Post", body: "Hi", user_id: 2 } postsTable) conn
      rows <- run (C.findWith postsTable usersTable) conn
      Array.length rows `shouldEqual` 3
      let r = case Array.head rows of
            Just x -> x
            Nothing -> { test_om_posts: { id: 0, title: "", body: "", user_id: 0 }, test_om_users: { id: 0, name: "", email: "", active: false, role: "" } }
      r.test_om_posts.title `shouldEqual` "First Post"
      r.test_om_users.name `shouldEqual` "Alice"

    it "findByIdWith joins by primary key" $ withPostsTable \conn -> do
      _ <- run (C.create { name: "Alice", email: "a@t.com", role: "admin" } usersTable) conn
      _ <- run (C.create { title: "My Post", body: "Content", user_id: 1 } postsTable) conn
      found <- run (C.findByIdWith 1 postsTable usersTable) conn
      r <- shouldBeJust found
      r.test_om_posts.title `shouldEqual` "My Post"
      r.test_om_users.name `shouldEqual` "Alice"

    it "findWithWhere joins with conditions" $ withPostsTable \conn -> do
      _ <- run (C.create { name: "Alice", email: "a@t.com", role: "admin" } usersTable) conn
      _ <- run (C.create { name: "Bob", email: "b@t.com", role: "user" } usersTable) conn
      _ <- run (C.create { title: "Post A", body: "A", user_id: 1 } postsTable) conn
      _ <- run (C.create { title: "Post B", body: "B", user_id: 2 } postsTable) conn
      rows <- run (C.findWithWhere { user_id: 1 } postsTable usersTable) conn
      Array.length rows `shouldEqual` 1
      let r = case Array.head rows of
            Just x -> x
            Nothing -> { test_om_posts: { id: 0, title: "", body: "", user_id: 0 }, test_om_users: { id: 0, name: "", email: "", active: false, role: "" } }
      r.test_om_posts.title `shouldEqual` "Post A"

    it "findIncluding nests children under parent" $ withPostsTable \conn -> do
      _ <- run (C.create { name: "Alice", email: "a@t.com", role: "admin" } usersTable) conn
      _ <- run (C.create { name: "Bob", email: "b@t.com", role: "user" } usersTable) conn
      _ <- run (C.create { title: "Post 1", body: "A", user_id: 1 } postsTable) conn
      _ <- run (C.create { title: "Post 2", body: "B", user_id: 1 } postsTable) conn
      rows <- run (C.findIncluding @"posts" usersTable postsTable) conn
      Array.length rows `shouldEqual` 2
      let alice = case Array.head rows of
            Just x -> x
            Nothing -> { id: 0, name: "", email: "", active: false, role: "", posts: [] }
      alice.name `shouldEqual` "Alice"
      Array.length alice.posts `shouldEqual` 2

    it "findByIdIncluding nests children for one parent" $ withPostsTable \conn -> do
      _ <- run (C.create { name: "Alice", email: "a@t.com", role: "admin" } usersTable) conn
      _ <- run (C.create { title: "Post 1", body: "A", user_id: 1 } postsTable) conn
      _ <- run (C.create { title: "Post 2", body: "B", user_id: 1 } postsTable) conn
      found <- run (C.findByIdIncluding @"posts" 1 usersTable postsTable) conn
      r <- shouldBeJust found
      r.name `shouldEqual` "Alice"
      Array.length r.posts `shouldEqual` 2

    it "findIncludingWhere nests children with conditions" $ withPostsTable \conn -> do
      _ <- run (C.create { name: "Alice", email: "a@t.com", role: "admin" } usersTable) conn
      _ <- run (C.create { name: "Bob", email: "b@t.com", role: "user" } usersTable) conn
      _ <- run (C.create { title: "Post 1", body: "A", user_id: 1 } postsTable) conn
      _ <- run (C.create { title: "Post 2", body: "B", user_id: 2 } postsTable) conn
      rows <- run (C.findIncludingWhere @"posts" { role: "admin" } usersTable postsTable) conn
      Array.length rows `shouldEqual` 1
      let r = case Array.head rows of
            Just x -> x
            Nothing -> { id: 0, name: "", email: "", active: false, role: "", posts: [] }
      r.name `shouldEqual` "Alice"
      Array.length r.posts `shouldEqual` 1

  describe "join combinator" do
    it "findJoined works on plain table" $ withUsersTable \conn -> do
      _ <- run (C.create { name: "Alice", email: "a@t.com", role: "admin" } usersTable) conn
      rows <- run (C.findAll usersTable) conn
      Array.length rows `shouldEqual` 1
      let r = case Array.head rows of
            Just x -> x
            Nothing -> { id: 0, name: "", email: "", active: false, role: "" }
      r.name `shouldEqual` "Alice"

    it "usersTable # join postsTable # findJoined" $ withPostsTable \conn -> do
      _ <- run (C.create { name: "Alice", email: "a@t.com", role: "admin" } usersTable) conn
      _ <- run (C.create { name: "Bob", email: "b@t.com", role: "user" } usersTable) conn
      _ <- run (C.create { title: "Post 1", body: "A", user_id: 1 } postsTable) conn
      _ <- run (C.create { title: "Post 2", body: "B", user_id: 1 } postsTable) conn
      _ <- run (C.create { title: "Post 3", body: "C", user_id: 2 } postsTable) conn
      rows <- run (C.findAll (usersTable # C.join postsTable)) conn
      Array.length rows `shouldEqual` 2
      let alice = case Array.head rows of
            Just x -> x
            Nothing -> { id: 0, name: "", email: "", active: false, role: "", test_om_posts: [] }
      alice.name `shouldEqual` "Alice"
      Array.length alice.test_om_posts `shouldEqual` 2

    it "usersTable # join postsTable # join commentsTable" $ withPostsAndCommentsTable \conn -> do
      _ <- run (C.create { name: "Alice", email: "a@t.com", role: "admin" } usersTable) conn
      _ <- run (C.create { title: "Post 1", body: "A", user_id: 1 } postsTable) conn
      _ <- run (C.create { title: "Post 2", body: "B", user_id: 1 } postsTable) conn
      _ <- run (C.create { text: "Nice!", user_id: 1 } commentsTable) conn
      rows <- run (C.findAll (usersTable # C.join postsTable # C.join commentsTable)) conn
      Array.length rows `shouldEqual` 1
      let r = case Array.head rows of
            Just x -> x
            Nothing -> { id: 0, name: "", email: "", active: false, role: "", test_om_posts: [], test_om_comments: [] }
      r.name `shouldEqual` "Alice"
      Array.length r.test_om_posts `shouldEqual` 2
      Array.length r.test_om_comments `shouldEqual` 1
