module Test.ClientOm where

import Prelude hiding (join)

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
import Yoga.Postgres.ClientOm
  ( OrderDir(..), avgOf, avgOfWhere, count, countWhere
  , create, createIfNotExists, createMany
  , deleteAll, deleteWhere, deleteWhereReturning
  , eq_, exists, existsWhere
  , findAfter, findAfterWhere, findAll, findAllWhere
  , findBefore, findBy, findById, findByIdIn
  , findByIdIncluding, findByIdWith
  , findDistinct, findDistinctWhere
  , findFirst, findFirstWhere
  , findIncluding, findIncludingWhere
  , findOneBy, findOneWhere, findOrdered
  , findWhereLimited, findWhereOrdered
  , findWith, findWithWhere
  , gt, gte, ilike, inArray, join, like_, lt, lte
  , maxOf, minOf, minOfWhere, ne, not_, or_
  , selectFrom, selectFromWhere, selectOneFrom, selectOneFromWhere
  , sumOf, sumOfWhere, updateWhere, upsert, upsertMany, withTransaction
  )
import Yoga.Postgres.Schema (Table, PrimaryKey, AutoIncrement, Unique, Default, DefaultExpr, ForeignKey, References, PGUUID)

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
testConnection =
  PG.postgres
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
      _ <- conn # run do usersTable # create { name: "Alice", email: "a@t.com", role: "admin" }
      _ <- conn # run do usersTable # create { name: "Bob", email: "b@t.com", role: "admin" }
      _ <- conn # run do usersTable # create { name: "Carol", email: "c@t.com", role: "user" }
      admins <- conn # run do usersTable # findBy @"role" "admin"
      Array.length admins `shouldEqual` 2

  describe "findOneBy" do
    it "returns Just for matching row, Nothing for missing" $ withUsersTable \conn -> do
      _ <- conn # run do usersTable # create { name: "Alice", email: "a@t.com", role: "admin" }
      found <- conn # run do usersTable # findOneBy @"email" "a@t.com"
      user <- shouldBeJust found
      user.name `shouldEqual` "Alice"
      missing <- conn # run do usersTable # findOneBy @"email" "nobody@t.com"
      isNothing missing `shouldEqual` true

  describe "findAllWhere" do
    it "returns rows matching multiple column conditions" $ withUsersTable \conn -> do
      _ <- conn # run do usersTable # create { name: "Alice", email: "a@t.com", role: "admin" }
      _ <- conn # run do usersTable # create { name: "Bob", email: "b@t.com", role: "admin" }
      _ <- conn # run do usersTable # create { name: "Carol", email: "c@t.com", role: "user" }
      alices <- conn # run do usersTable # findAllWhere { name: "Alice", role: "admin" }
      Array.length alices `shouldEqual` 1
      alice <- shouldBeJust (Array.head alices)
      alice.email `shouldEqual` "a@t.com"

  describe "findOneWhere" do
    it "returns Just/Nothing for multi-column conditions" $ withUsersTable \conn -> do
      _ <- conn # run do usersTable # create { name: "Alice", email: "a@t.com", role: "admin" }
      found <- conn # run do usersTable # findOneWhere { name: "Alice", role: "admin" }
      user <- shouldBeJust found
      user.email `shouldEqual` "a@t.com"
      missing <- conn # run do usersTable # findOneWhere { name: "Alice", role: "user" }
      isNothing missing `shouldEqual` true

  describe "count" do
    it "counts all rows in a table" $ withUsersTable \conn -> do
      n0 <- conn # runNoErr do usersTable # count
      n0 `shouldEqual` 0
      _ <- conn # run do usersTable # create { name: "Alice", email: "a@t.com", role: "admin" }
      _ <- conn # run do usersTable # create { name: "Bob", email: "b@t.com", role: "user" }
      n2 <- conn # runNoErr do usersTable # count
      n2 `shouldEqual` 2

  describe "countWhere" do
    it "counts rows matching conditions" $ withUsersTable \conn -> do
      _ <- conn # run do usersTable # create { name: "Alice", email: "a@t.com", role: "admin" }
      _ <- conn # run do usersTable # create { name: "Bob", email: "b@t.com", role: "user" }
      _ <- conn # run do usersTable # create { name: "Carol", email: "c@t.com", role: "admin" }
      n <- conn # runNoErr do usersTable # countWhere { role: "admin" }
      n `shouldEqual` 2

  describe "exists" do
    it "checks existence by primary key" $ withUsersTable \conn -> do
      created <- conn # run do usersTable # create { name: "Alice", email: "a@t.com", role: "admin" }
      user <- shouldBeJust created
      yes <- conn # runNoErr do usersTable # exists user.id
      yes `shouldEqual` true
      no <- conn # runNoErr do usersTable # exists 99999
      no `shouldEqual` false

  describe "existsWhere" do
    it "checks existence by multiple conditions" $ withUsersTable \conn -> do
      _ <- conn # run do usersTable # create { name: "Alice", email: "a@t.com", role: "admin" }
      _ <- conn # run do usersTable # create { name: "Bob", email: "b@t.com", role: "user" }
      yes <- conn # runNoErr do usersTable # existsWhere { name: "Alice", role: "admin" }
      yes `shouldEqual` true
      no <- conn # runNoErr do usersTable # existsWhere { name: "Alice", role: "user" }
      no `shouldEqual` false

  describe "createMany" do
    it "bulk inserts records and handles empty arrays" $ withUsersTable \conn -> do
      let noUsers = [] :: Array { name :: String, email :: String, role :: String }
      empty <- conn # run do usersTable # createMany noUsers
      Array.length empty `shouldEqual` 0
      users <- conn # run do
        usersTable # createMany
          [ { name: "Alice", email: "a@t.com", role: "admin" }
          , { name: "Bob", email: "b@t.com", role: "user" }
          , { name: "Carol", email: "c@t.com", role: "user" }
          ]
      Array.length users `shouldEqual` 3
      n <- conn # runNoErr do usersTable # count
      n `shouldEqual` 3

  describe "upsert" do
    it "inserts or updates on primary key conflict" $ withSettingsTable \conn -> do
      inserted <- conn # run do settingsTable # upsert { key: "theme", value: "dark" }
      r1 <- shouldBeJust inserted
      r1.value `shouldEqual` "dark"
      updated <- conn # run do settingsTable # upsert { key: "theme", value: "light" }
      r2 <- shouldBeJust updated
      r2.value `shouldEqual` "light"
      n <- conn # runNoErr do settingsTable # count
      n `shouldEqual` 1

  describe "deleteAll" do
    it "deletes all rows and returns count" $ withUsersTable \conn -> do
      _ <- conn # run do usersTable # create { name: "Alice", email: "a@t.com", role: "admin" }
      _ <- conn # run do usersTable # create { name: "Bob", email: "b@t.com", role: "user" }
      deleted <- conn # runNoErr do usersTable # deleteAll
      deleted `shouldEqual` 2
      n <- conn # runNoErr do usersTable # count
      n `shouldEqual` 0

  describe "deleteWhere" do
    it "deletes rows matching conditions and returns count" $ withUsersTable \conn -> do
      _ <- conn # run do usersTable # create { name: "Alice", email: "a@t.com", role: "admin" }
      _ <- conn # run do usersTable # create { name: "Bob", email: "b@t.com", role: "user" }
      _ <- conn # run do usersTable # create { name: "Carol", email: "c@t.com", role: "user" }
      deleted <- conn # runNoErr do usersTable # deleteWhere { role: "user" }
      deleted `shouldEqual` 2
      remaining <- conn # runNoErr do usersTable # count
      remaining `shouldEqual` 1

  describe "updateWhere" do
    it "updates rows matching conditions and returns updated rows" $ withUsersTable \conn -> do
      _ <- conn # run do usersTable # create { name: "Alice", email: "a@t.com", role: "admin" }
      _ <- conn # run do usersTable # create { name: "Bob", email: "b@t.com", role: "user" }
      _ <- conn # run do usersTable # create { name: "Carol", email: "c@t.com", role: "user" }
      updated <- conn # run do usersTable # updateWhere { role: "user" } { role: "member" }
      Array.length updated `shouldEqual` 2
      members <- conn # run do usersTable # findBy @"role" "member"
      Array.length members `shouldEqual` 2

  describe "createIfNotExists" do
    it "inserts new row or returns Nothing on conflict" $ withSettingsTable \conn -> do
      inserted <- conn # run do settingsTable # createIfNotExists { key: "theme", value: "dark" }
      r1 <- shouldBeJust inserted
      r1.value `shouldEqual` "dark"
      skipped <- conn # run do settingsTable # createIfNotExists { key: "theme", value: "light" }
      isNothing skipped `shouldEqual` true
      found <- conn # run do settingsTable # findOneBy @"key" "theme"
      existing <- shouldBeJust found
      existing.value `shouldEqual` "dark"

  describe "upsertMany" do
    it "bulk upserts with ON CONFLICT DO UPDATE" $ withSettingsTable \conn -> do
      _ <- conn # run do
        settingsTable # upsertMany
          [ { key: "theme", value: "dark" }
          , { key: "lang", value: "en" }
          ]
      n1 <- conn # runNoErr do settingsTable # count
      n1 `shouldEqual` 2
      updated <- conn # run do
        settingsTable # upsertMany
          [ { key: "theme", value: "light" }
          , { key: "lang", value: "de" }
          , { key: "tz", value: "UTC" }
          ]
      Array.length updated `shouldEqual` 3
      n2 <- conn # runNoErr do settingsTable # count
      n2 `shouldEqual` 3
      found <- conn # run do settingsTable # findOneBy @"key" "theme"
      setting <- shouldBeJust found
      setting.value `shouldEqual` "light"

  describe "findByIdIn" do
    it "finds rows by array of primary keys" $ withUsersTable \conn -> do
      created1 <- conn # run do usersTable # create { name: "Alice", email: "a@t.com", role: "admin" }
      u1 <- shouldBeJust created1
      created2 <- conn # run do usersTable # create { name: "Bob", email: "b@t.com", role: "user" }
      u2 <- shouldBeJust created2
      _ <- conn # run do usersTable # create { name: "Carol", email: "c@t.com", role: "user" }
      found <- conn # run do usersTable # findByIdIn [ u1.id, u2.id ]
      Array.length found `shouldEqual` 2
      empty <- conn # run do usersTable # findByIdIn ([] :: Array Int)
      Array.length empty `shouldEqual` 0

  describe "cursor pagination" do
    it "findFirst returns first page with hasMore" $ withUsersTable \conn -> do
      _ <- conn # run do
        usersTable # createMany
          [ { name: "Alice", email: "a@t.com", role: "admin" }
          , { name: "Bob", email: "b@t.com", role: "user" }
          , { name: "Carol", email: "c@t.com", role: "user" }
          , { name: "Dave", email: "d@t.com", role: "user" }
          , { name: "Eve", email: "e@t.com", role: "admin" }
          ]
      page1 <- conn # run do usersTable # findFirst @"id" 2
      Array.length page1.items `shouldEqual` 2
      page1.hasMore `shouldEqual` true

    it "findAfter paginates forward through all pages" $ withUsersTable \conn -> do
      _ <- conn # run do
        usersTable # createMany
          [ { name: "Alice", email: "a@t.com", role: "admin" }
          , { name: "Bob", email: "b@t.com", role: "user" }
          , { name: "Carol", email: "c@t.com", role: "user" }
          , { name: "Dave", email: "d@t.com", role: "user" }
          , { name: "Eve", email: "e@t.com", role: "admin" }
          ]
      page1 <- conn # run do usersTable # findFirst @"id" 2
      let
        lastId = case Array.last page1.items of
          Just u -> u.id
          Nothing -> 0
      page2 <- conn # run do usersTable # findAfter @"id" lastId 2
      Array.length page2.items `shouldEqual` 2
      page2.hasMore `shouldEqual` true
      let
        lastId2 = case Array.last page2.items of
          Just u -> u.id
          Nothing -> 0
      page3 <- conn # run do usersTable # findAfter @"id" lastId2 2
      Array.length page3.items `shouldEqual` 1
      page3.hasMore `shouldEqual` false

    it "findBefore paginates backward" $ withUsersTable \conn -> do
      _ <- conn # run do
        usersTable # createMany
          [ { name: "Alice", email: "a@t.com", role: "admin" }
          , { name: "Bob", email: "b@t.com", role: "user" }
          , { name: "Carol", email: "c@t.com", role: "user" }
          , { name: "Dave", email: "d@t.com", role: "user" }
          , { name: "Eve", email: "e@t.com", role: "admin" }
          ]
      all <- conn # run do usersTable # findAll
      let
        lastUser = case Array.last all of
          Just u -> u
          Nothing -> { id: 0, name: "", email: "", active: true, role: "" }
      page <- conn # run do usersTable # findBefore @"id" lastUser.id 2
      Array.length page.items `shouldEqual` 2
      page.hasMore `shouldEqual` true

    it "findAfterWhere paginates with conditions" $ withUsersTable \conn -> do
      _ <- conn # run do
        usersTable # createMany
          [ { name: "Alice", email: "a@t.com", role: "admin" }
          , { name: "Bob", email: "b@t.com", role: "user" }
          , { name: "Carol", email: "c@t.com", role: "user" }
          , { name: "Dave", email: "d@t.com", role: "user" }
          , { name: "Eve", email: "e@t.com", role: "admin" }
          ]
      page1 <- conn # run do usersTable # findFirstWhere @"id" { role: "user" } 2
      Array.length page1.items `shouldEqual` 2
      page1.hasMore `shouldEqual` true
      let
        lastId = case Array.last page1.items of
          Just u -> u.id
          Nothing -> 0
      page2 <- conn # run do usersTable # findAfterWhere @"id" { role: "user" } lastId 2
      Array.length page2.items `shouldEqual` 1
      page2.hasMore `shouldEqual` false

  describe "newtypes" do
    it "PGUUID round-trip: create, findById, findBy, findOneBy, exists" $ withUuidTable \conn -> do
      created <- conn # run do uuidTable # create { label: "first" }
      row <- shouldBeJust created
      row.label `shouldEqual` "first"
      found <- conn # run do uuidTable # findById row.id
      r2 <- shouldBeJust found
      r2.label `shouldEqual` "first"
      byCol <- conn # run do uuidTable # findBy @"label" "first"
      Array.length byCol `shouldEqual` 1
      byId <- conn # run do uuidTable # findOneBy @"id" row.id
      r3 <- shouldBeJust byId
      r3.label `shouldEqual` "first"
      yes <- conn # runNoErr do uuidTable # exists row.id
      yes `shouldEqual` true

  describe "WHERE operators" do
    it "gt, gte, lt, lte filter by comparison" $ withUsersTable \conn -> do
      _ <- conn # run do
        usersTable # createMany
          [ { name: "Alice", email: "a@t.com", role: "admin" }
          , { name: "Bob", email: "b@t.com", role: "user" }
          , { name: "Carol", email: "c@t.com", role: "user" }
          ]
      all <- conn # run do usersTable # findAll
      let
        id1 = case Array.head all of
          Just u -> u.id
          Nothing -> 0
      gtRows <- conn # run do usersTable # findAllWhere { id: gt id1 }
      Array.length gtRows `shouldEqual` 2
      gteRows <- conn # run do usersTable # findAllWhere { id: gte id1 }
      Array.length gteRows `shouldEqual` 3
      ltRows <- conn # run do usersTable # findAllWhere { id: lt (id1 + 3) }
      Array.length ltRows `shouldEqual` 3
      lteRows <- conn # run do usersTable # findAllWhere { id: lte id1 }
      Array.length lteRows `shouldEqual` 1

    it "ne filters out matching rows" $ withUsersTable \conn -> do
      _ <- conn # run do
        usersTable # createMany
          [ { name: "Alice", email: "a@t.com", role: "admin" }
          , { name: "Bob", email: "b@t.com", role: "user" }
          , { name: "Carol", email: "c@t.com", role: "user" }
          ]
      rows <- conn # run do usersTable # findAllWhere { role: ne "admin" }
      Array.length rows `shouldEqual` 2

    it "like_ and ilike match patterns" $ withUsersTable \conn -> do
      _ <- conn # run do
        usersTable # createMany
          [ { name: "Alice", email: "a@t.com", role: "admin" }
          , { name: "Bob", email: "b@t.com", role: "user" }
          , { name: "Carol", email: "c@t.com", role: "user" }
          ]
      likeRows <- conn # run do usersTable # findAllWhere { name: like_ "A%" }
      Array.length likeRows `shouldEqual` 1
      ilikeRows <- conn # run do usersTable # findAllWhere { name: ilike "a%" }
      Array.length ilikeRows `shouldEqual` 1

    it "inArray matches values in list" $ withUsersTable \conn -> do
      _ <- conn # run do
        usersTable # createMany
          [ { name: "Alice", email: "a@t.com", role: "admin" }
          , { name: "Bob", email: "b@t.com", role: "user" }
          , { name: "Carol", email: "c@t.com", role: "mod" }
          ]
      rows <- conn # run do usersTable # findAllWhere { role: inArray [ "admin", "mod" ] }
      Array.length rows `shouldEqual` 2

    it "or_ combines conditions" $ withUsersTable \conn -> do
      _ <- conn # run do
        usersTable # createMany
          [ { name: "Alice", email: "a@t.com", role: "admin" }
          , { name: "Bob", email: "b@t.com", role: "user" }
          , { name: "Carol", email: "c@t.com", role: "mod" }
          ]
      rows <- conn # run do usersTable # findAllWhere { role: or_ (eq_ "admin") (eq_ "mod") }
      Array.length rows `shouldEqual` 2

    it "not_ negates conditions" $ withUsersTable \conn -> do
      _ <- conn # run do
        usersTable # createMany
          [ { name: "Alice", email: "a@t.com", role: "admin" }
          , { name: "Bob", email: "b@t.com", role: "user" }
          , { name: "Carol", email: "c@t.com", role: "user" }
          ]
      rows <- conn # run do usersTable # findAllWhere { role: not_ (eq_ "admin") }
      Array.length rows `shouldEqual` 2

    it "operators compose with countWhere and deleteWhere" $ withUsersTable \conn -> do
      _ <- conn # run do
        usersTable # createMany
          [ { name: "Alice", email: "a@t.com", role: "admin" }
          , { name: "Bob", email: "b@t.com", role: "user" }
          , { name: "Carol", email: "c@t.com", role: "user" }
          ]
      n <- conn # runNoErr do usersTable # countWhere { role: ne "admin" }
      n `shouldEqual` 2
      deleted <- conn # runNoErr do usersTable # deleteWhere { role: ne "admin" }
      deleted `shouldEqual` 2

  describe "ordering" do
    it "findOrdered sorts results" $ withUsersTable \conn -> do
      _ <- conn # run do
        usersTable # createMany
          [ { name: "Carol", email: "c@t.com", role: "user" }
          , { name: "Alice", email: "a@t.com", role: "admin" }
          , { name: "Bob", email: "b@t.com", role: "user" }
          ]
      asc <- conn # run do usersTable # findOrdered @"name" Asc
      (map _.name asc) `shouldEqual` [ "Alice", "Bob", "Carol" ]
      desc <- conn # run do usersTable # findOrdered @"name" Desc
      (map _.name desc) `shouldEqual` [ "Carol", "Bob", "Alice" ]

    it "findWhereOrdered filters and sorts" $ withUsersTable \conn -> do
      _ <- conn # run do
        usersTable # createMany
          [ { name: "Carol", email: "c@t.com", role: "user" }
          , { name: "Alice", email: "a@t.com", role: "admin" }
          , { name: "Bob", email: "b@t.com", role: "user" }
          ]
      rows <- conn # run do usersTable # findWhereOrdered @"name" { role: "user" } Asc
      (map _.name rows) `shouldEqual` [ "Bob", "Carol" ]

    it "findWhereLimited paginates with offset" $ withUsersTable \conn -> do
      _ <- conn # run do
        usersTable # createMany
          [ { name: "Alice", email: "a@t.com", role: "user" }
          , { name: "Bob", email: "b@t.com", role: "user" }
          , { name: "Carol", email: "c@t.com", role: "user" }
          , { name: "Dave", email: "d@t.com", role: "user" }
          ]
      page1 <- conn # run do usersTable # findWhereLimited @"name" { role: "user" } Asc { limit: 2, offset: 0 }
      (map _.name page1) `shouldEqual` [ "Alice", "Bob" ]
      page2 <- conn # run do usersTable # findWhereLimited @"name" { role: "user" } Asc { limit: 2, offset: 2 }
      (map _.name page2) `shouldEqual` [ "Carol", "Dave" ]

  describe "aggregations" do
    it "sumOf sums a numeric column" $ withUsersTable \conn -> do
      _ <- conn # run do
        usersTable # createMany
          [ { name: "Alice", email: "a@t.com", role: "admin" }
          , { name: "Bob", email: "b@t.com", role: "user" }
          , { name: "Carol", email: "c@t.com", role: "user" }
          ]
      total <- conn # runNoErr do usersTable # sumOf @"id"
      (total > 0.0) `shouldEqual` true
      emptySum <- conn # runNoErr do usersTable # sumOfWhere @"id" { role: "nobody" }
      emptySum `shouldEqual` 0.0

    it "avgOf averages a numeric column" $ withUsersTable \conn -> do
      _ <- conn # run do
        usersTable # createMany
          [ { name: "Alice", email: "a@t.com", role: "admin" }
          , { name: "Bob", email: "b@t.com", role: "user" }
          ]
      avg <- conn # runNoErr do usersTable # avgOf @"id"
      isNothing avg `shouldEqual` false
      emptyAvg <- conn # runNoErr do usersTable # avgOfWhere @"id" { role: "nobody" }
      isNothing emptyAvg `shouldEqual` true

    it "minOf and maxOf find extremes" $ withUsersTable \conn -> do
      _ <- conn # run do
        usersTable # createMany
          [ { name: "Alice", email: "a@t.com", role: "admin" }
          , { name: "Bob", email: "b@t.com", role: "user" }
          , { name: "Carol", email: "c@t.com", role: "user" }
          ]
      minName <- conn # run do usersTable # minOf @"name"
      minName `shouldEqual` (Just "Alice")
      maxName <- conn # run do usersTable # maxOf @"name"
      maxName `shouldEqual` (Just "Carol")
      noMin <- conn # run do usersTable # minOfWhere @"name" { role: "nobody" }
      isNothing noMin `shouldEqual` true

  describe "distinct" do
    it "findDistinct returns unique column values" $ withUsersTable \conn -> do
      _ <- conn # run do
        usersTable # createMany
          [ { name: "Alice", email: "a@t.com", role: "admin" }
          , { name: "Bob", email: "b@t.com", role: "user" }
          , { name: "Carol", email: "c@t.com", role: "user" }
          ]
      roles <- conn # run do usersTable # findDistinct @"role"
      Array.sort roles `shouldEqual` [ "admin", "user" ]

    it "findDistinctWhere with conditions" $ withUsersTable \conn -> do
      _ <- conn # run do
        usersTable # createMany
          [ { name: "Alice", email: "a@t.com", role: "admin" }
          , { name: "Bob", email: "b@t.com", role: "user" }
          , { name: "Carol", email: "c@t.com", role: "user" }
          ]
      roles <- conn # run do usersTable # findDistinctWhere @"role" { active: true }
      Array.sort roles `shouldEqual` [ "admin", "user" ]

  describe "deleteWhereReturning" do
    it "returns deleted rows" $ withUsersTable \conn -> do
      _ <- conn # run do
        usersTable # createMany
          [ { name: "Alice", email: "a@t.com", role: "admin" }
          , { name: "Bob", email: "b@t.com", role: "user" }
          , { name: "Carol", email: "c@t.com", role: "user" }
          ]
      deleted <- conn # run do usersTable # deleteWhereReturning { role: "user" }
      Array.length deleted `shouldEqual` 2
      Array.sort (map _.name deleted) `shouldEqual` [ "Bob", "Carol" ]
      remaining <- conn # runNoErr do usersTable # count
      remaining `shouldEqual` 1

  describe "withTransaction" do
    it "commits on success" $ withUsersTable \conn -> do
      conn # run do
        withTransaction do
          _ <- usersTable # create { name: "Alice", email: "a@t.com", role: "admin" }
          _ <- usersTable # create { name: "Bob", email: "b@t.com", role: "user" }
          pure unit
      n <- conn # runNoErr do usersTable # count
      n `shouldEqual` 2

  describe "partial select" do
    it "selectFrom picks specific columns" $ withUsersTable \conn -> do
      _ <- conn # run do usersTable # create { name: "Alice", email: "a@t.com", role: "admin" }
      _ <- conn # run do usersTable # create { name: "Bob", email: "b@t.com", role: "user" }
      rows <- conn # run do usersTable # selectFrom @"name, email"
      Array.length rows `shouldEqual` 2
      let
        first = case Array.head rows of
          Just r -> r
          Nothing -> { name: "", email: "" }
      first.name `shouldEqual` "Alice"
      first.email `shouldEqual` "a@t.com"

    it "selectOneFrom returns Maybe with picked columns" $ withUsersTable \conn -> do
      _ <- conn # run do usersTable # create { name: "Alice", email: "a@t.com", role: "admin" }
      found <- conn # run do usersTable # selectOneFrom @"name, role"
      r <- shouldBeJust found
      r.name `shouldEqual` "Alice"
      r.role `shouldEqual` "admin"

    it "selectFromWhere filters and picks columns" $ withUsersTable \conn -> do
      _ <- conn # run do usersTable # create { name: "Alice", email: "a@t.com", role: "admin" }
      _ <- conn # run do usersTable # create { name: "Bob", email: "b@t.com", role: "user" }
      _ <- conn # run do usersTable # create { name: "Carol", email: "c@t.com", role: "user" }
      rows <- conn # run do usersTable # selectFromWhere @"name" { role: "user" }
      Array.length rows `shouldEqual` 2
      Array.sort (map _.name rows) `shouldEqual` [ "Bob", "Carol" ]

    it "selectFromWhere works with operators" $ withUsersTable \conn -> do
      _ <- conn # run do
        usersTable # createMany
          [ { name: "Alice", email: "a@t.com", role: "admin" }
          , { name: "Bob", email: "b@t.com", role: "user" }
          , { name: "Carol", email: "c@t.com", role: "mod" }
          ]
      rows <- conn # run do usersTable # selectFromWhere @"name" { role: ne "admin" }
      Array.length rows `shouldEqual` 2

    it "selectOneFromWhere returns Maybe with conditions" $ withUsersTable \conn -> do
      _ <- conn # run do usersTable # create { name: "Alice", email: "a@t.com", role: "admin" }
      _ <- conn # run do usersTable # create { name: "Bob", email: "b@t.com", role: "user" }
      found <- conn # run do usersTable # selectOneFromWhere @"email" { name: "Bob" }
      r <- shouldBeJust found
      r.email `shouldEqual` "b@t.com"
      missing <- conn # run do usersTable # selectOneFromWhere @"email" { name: "Nobody" }
      isNothing missing `shouldEqual` true

  describe "joins (ORMy)" do
    it "findWith joins child to parent" $ withPostsTable \conn -> do
      _ <- conn # run do usersTable # create { name: "Alice", email: "a@t.com", role: "admin" }
      _ <- conn # run do usersTable # create { name: "Bob", email: "b@t.com", role: "user" }
      _ <- conn # run do postsTable # create { title: "First Post", body: "Hello", user_id: 1 }
      _ <- conn # run do postsTable # create { title: "Second Post", body: "World", user_id: 1 }
      _ <- conn # run do postsTable # create { title: "Bob's Post", body: "Hi", user_id: 2 }
      rows <- conn # run do findWith postsTable usersTable
      Array.length rows `shouldEqual` 3
      let
        r = case Array.head rows of
          Just x -> x
          Nothing -> { test_om_posts: { id: 0, title: "", body: "", user_id: 0 }, test_om_users: { id: 0, name: "", email: "", active: false, role: "" } }
      r.test_om_posts.title `shouldEqual` "First Post"
      r.test_om_users.name `shouldEqual` "Alice"

    it "findByIdWith joins by primary key" $ withPostsTable \conn -> do
      _ <- conn # run do usersTable # create { name: "Alice", email: "a@t.com", role: "admin" }
      _ <- conn # run do postsTable # create { title: "My Post", body: "Content", user_id: 1 }
      found <- conn # run do findByIdWith 1 postsTable usersTable
      r <- shouldBeJust found
      r.test_om_posts.title `shouldEqual` "My Post"
      r.test_om_users.name `shouldEqual` "Alice"

    it "findWithWhere joins with conditions" $ withPostsTable \conn -> do
      _ <- conn # run do usersTable # create { name: "Alice", email: "a@t.com", role: "admin" }
      _ <- conn # run do usersTable # create { name: "Bob", email: "b@t.com", role: "user" }
      _ <- conn # run do postsTable # create { title: "Post A", body: "A", user_id: 1 }
      _ <- conn # run do postsTable # create { title: "Post B", body: "B", user_id: 2 }
      rows <- conn # run do findWithWhere { user_id: 1 } postsTable usersTable
      Array.length rows `shouldEqual` 1
      let
        r = case Array.head rows of
          Just x -> x
          Nothing -> { test_om_posts: { id: 0, title: "", body: "", user_id: 0 }, test_om_users: { id: 0, name: "", email: "", active: false, role: "" } }
      r.test_om_posts.title `shouldEqual` "Post A"

    it "findIncluding nests children under parent" $ withPostsTable \conn -> do
      _ <- conn # run do usersTable # create { name: "Alice", email: "a@t.com", role: "admin" }
      _ <- conn # run do usersTable # create { name: "Bob", email: "b@t.com", role: "user" }
      _ <- conn # run do postsTable # create { title: "Post 1", body: "A", user_id: 1 }
      _ <- conn # run do postsTable # create { title: "Post 2", body: "B", user_id: 1 }
      rows <- conn # run do findIncluding @"posts" usersTable postsTable
      Array.length rows `shouldEqual` 2
      let
        alice = case Array.head rows of
          Just x -> x
          Nothing -> { id: 0, name: "", email: "", active: false, role: "", posts: [] }
      alice.name `shouldEqual` "Alice"
      Array.length alice.posts `shouldEqual` 2

    it "findByIdIncluding nests children for one parent" $ withPostsTable \conn -> do
      _ <- conn # run do usersTable # create { name: "Alice", email: "a@t.com", role: "admin" }
      _ <- conn # run do postsTable # create { title: "Post 1", body: "A", user_id: 1 }
      _ <- conn # run do postsTable # create { title: "Post 2", body: "B", user_id: 1 }
      found <- conn # run do findByIdIncluding @"posts" 1 usersTable postsTable
      r <- shouldBeJust found
      r.name `shouldEqual` "Alice"
      Array.length r.posts `shouldEqual` 2

    it "findIncludingWhere nests children with conditions" $ withPostsTable \conn -> do
      _ <- conn # run do usersTable # create { name: "Alice", email: "a@t.com", role: "admin" }
      _ <- conn # run do usersTable # create { name: "Bob", email: "b@t.com", role: "user" }
      _ <- conn # run do postsTable # create { title: "Post 1", body: "A", user_id: 1 }
      _ <- conn # run do postsTable # create { title: "Post 2", body: "B", user_id: 2 }
      rows <- conn # run do findIncludingWhere @"posts" { role: "admin" } usersTable postsTable
      Array.length rows `shouldEqual` 1
      let
        r = case Array.head rows of
          Just x -> x
          Nothing -> { id: 0, name: "", email: "", active: false, role: "", posts: [] }
      r.name `shouldEqual` "Alice"
      Array.length r.posts `shouldEqual` 1

  describe "join combinator" do
    it "findAll on plain table" $ withUsersTable \conn -> do
      _ <- conn # run do usersTable # create { name: "Alice", email: "a@t.com", role: "admin" }
      rows <- conn # run do usersTable # findAll
      Array.length rows `shouldEqual` 1
      let
        r = case Array.head rows of
          Just x -> x
          Nothing -> { id: 0, name: "", email: "", active: false, role: "" }
      r.name `shouldEqual` "Alice"

    it "usersTable # join postsTable # findAll" $ withPostsTable \conn -> do
      _ <- conn # run do usersTable # create { name: "Alice", email: "a@t.com", role: "admin" }
      _ <- conn # run do usersTable # create { name: "Bob", email: "b@t.com", role: "user" }
      _ <- conn # run do postsTable # create { title: "Post 1", body: "A", user_id: 1 }
      _ <- conn # run do postsTable # create { title: "Post 2", body: "B", user_id: 1 }
      _ <- conn # run do postsTable # create { title: "Post 3", body: "C", user_id: 2 }
      rows <- conn # run do (usersTable # join postsTable) # findAll
      Array.length rows `shouldEqual` 2
      let
        alice = case Array.head rows of
          Just x -> x
          Nothing -> { id: 0, name: "", email: "", active: false, role: "", test_om_posts: [] }
      alice.name `shouldEqual` "Alice"
      Array.length alice.test_om_posts `shouldEqual` 2

    it "usersTable # join postsTable # join commentsTable" $ withPostsAndCommentsTable \conn -> do
      _ <- conn # run do usersTable # create { name: "Alice", email: "a@t.com", role: "admin" }
      _ <- conn # run do postsTable # create { title: "Post 1", body: "A", user_id: 1 }
      _ <- conn # run do postsTable # create { title: "Post 2", body: "B", user_id: 1 }
      _ <- conn # run do commentsTable # create { text: "Nice!", user_id: 1 }
      rows <- conn # run do (usersTable # join postsTable # join commentsTable) # findAll
      Array.length rows `shouldEqual` 1
      let
        r = case Array.head rows of
          Just x -> x
          Nothing -> { id: 0, name: "", email: "", active: false, role: "", test_om_posts: [], test_om_comments: [] }
      r.name `shouldEqual` "Alice"
      Array.length r.test_om_posts `shouldEqual` 2
      Array.length r.test_om_comments `shouldEqual` 1
