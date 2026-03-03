module Test.ClientOm where

import Prelude hiding (join)

import Control.Monad.Error.Class (throwError)
import Data.Array as Array
import Data.Maybe (Maybe(..), isNothing)
import Effect.Aff (Aff)
import Effect.Class (class MonadEffect, liftEffect)
import Effect.Exception as Exception
import Foreign (MultipleErrors)
import Test.Spec (Spec, describe, it)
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
  , findIncluding
  , findOneBy, findOneWhere, findOrdered
  , findWhereLimited
  , findWith, findWithWhere
  , gt, gte, ilike, inArray, join, like_, lt, lte
  , maxOf, minOf, minOfWhere, ne, not_, or_
  , selectFrom, selectFromWhere, selectOneFrom, selectOneFromWhere
  , sumOf, sumOfWhere, updateWhere, upsert, upsertMany, withTransaction
  )
import Yoga.Postgres.Schema (Table, PrimaryKey, AutoIncrement, Unique, Default, DefaultExpr, ForeignKey, References, PGUUID)

spec :: Spec Unit
spec = describe "ClientOm" do

  describe "Creating records" do
    it "inserts a record and returns it with generated fields" $ withUsersTable do
      created <- usersTable # create { name: "Alice", email: "a@t.com", role: "admin" }
      alice <- shouldBeJust created
      alice.name `shouldEqual` "Alice"
      (alice.id > 0) `shouldEqual` true

    it "lets the database fill in defaults" $ withUsersTable do
      created <- usersTable # create { name: "Alice", email: "a@t.com", role: "admin" }
      alice <- shouldBeJust created
      alice.active `shouldEqual` true

    it "inserts many records at once" $ withUsersTable do
      let noUsers = [] :: Array { name :: String, email :: String, role :: String }
      empty <- usersTable # createMany noUsers
      Array.length empty `shouldEqual` 0
      users <- usersTable # createMany
        [ { name: "Alice", email: "a@t.com", role: "admin" }
        , { name: "Bob", email: "b@t.com", role: "user" }
        , { name: "Carol", email: "c@t.com", role: "user" }
        ]
      Array.length users `shouldEqual` 3
      n <- usersTable # count
      n `shouldEqual` 3

    it "skips insert when a conflict would occur" $ withSettingsTable do
      inserted <- settingsTable # createIfNotExists { key: "theme", value: "dark" }
      r1 <- shouldBeJust inserted
      r1.value `shouldEqual` "dark"
      skipped <- settingsTable # createIfNotExists { key: "theme", value: "light" }
      isNothing skipped `shouldEqual` true
      found <- settingsTable # findOneBy @"key" "theme"
      existing <- shouldBeJust found
      existing.value `shouldEqual` "dark"

    it "upserts: inserts or updates on conflict" $ withSettingsTable do
      inserted <- settingsTable # upsert { key: "theme", value: "dark" }
      r1 <- shouldBeJust inserted
      r1.value `shouldEqual` "dark"
      updated <- settingsTable # upsert { key: "theme", value: "light" }
      r2 <- shouldBeJust updated
      r2.value `shouldEqual` "light"
      n <- settingsTable # count
      n `shouldEqual` 1

    it "bulk upserts a batch" $ withSettingsTable do
      _ <- settingsTable # upsertMany
        [ { key: "theme", value: "dark" }
        , { key: "lang", value: "en" }
        ]
      n1 <- settingsTable # count
      n1 `shouldEqual` 2
      updated <- settingsTable # upsertMany
        [ { key: "theme", value: "light" }
        , { key: "lang", value: "de" }
        , { key: "tz", value: "UTC" }
        ]
      Array.length updated `shouldEqual` 3
      n2 <- settingsTable # count
      n2 `shouldEqual` 3
      found <- settingsTable # findOneBy @"key" "theme"
      setting <- shouldBeJust found
      setting.value `shouldEqual` "light"

  describe "Finding records" do
    it "finds a single record by primary key" $ withUsersTable do
      created <- usersTable # create { name: "Alice", email: "a@t.com", role: "admin" }
      alice <- shouldBeJust created
      found <- usersTable # findById alice.id
      r <- shouldBeJust found
      r.name `shouldEqual` "Alice"

    it "finds a single record by any unique column" $ withUsersTable do
      _ <- usersTable # create { name: "Alice", email: "a@t.com", role: "admin" }
      found <- usersTable # findOneBy @"email" "a@t.com"
      alice <- shouldBeJust found
      alice.name `shouldEqual` "Alice"

    it "finds all records matching a column value" $ withUsersTable do
      _ <- usersTable # create { name: "Alice", email: "a@t.com", role: "admin" }
      _ <- usersTable # create { name: "Bob", email: "b@t.com", role: "admin" }
      _ <- usersTable # create { name: "Carol", email: "c@t.com", role: "user" }
      admins <- usersTable # findBy @"role" "admin"
      Array.length admins `shouldEqual` 2

    it "finds all records matching multiple conditions" $ withUsersTable do
      _ <- usersTable # create { name: "Alice", email: "a@t.com", role: "admin" }
      _ <- usersTable # create { name: "Bob", email: "b@t.com", role: "admin" }
      _ <- usersTable # create { name: "Carol", email: "c@t.com", role: "user" }
      alices <- usersTable # findAllWhere { name: "Alice", role: "admin" }
      Array.length alices `shouldEqual` 1
      alice <- shouldBeJust (Array.head alices)
      alice.email `shouldEqual` "a@t.com"

    it "returns Nothing when no record matches" $ withUsersTable do
      _ <- usersTable # create { name: "Alice", email: "a@t.com", role: "admin" }
      missing <- usersTable # findOneBy @"email" "nobody@t.com"
      isNothing missing `shouldEqual` true
      alsoMissing <- usersTable # findOneWhere { name: "Alice", role: "user" }
      isNothing alsoMissing `shouldEqual` true

    it "finds records by a list of primary keys" $ withUsersTable do
      created1 <- usersTable # create { name: "Alice", email: "a@t.com", role: "admin" }
      u1 <- shouldBeJust created1
      created2 <- usersTable # create { name: "Bob", email: "b@t.com", role: "user" }
      u2 <- shouldBeJust created2
      _ <- usersTable # create { name: "Carol", email: "c@t.com", role: "user" }
      found <- usersTable # findByIdIn [ u1.id, u2.id ]
      Array.length found `shouldEqual` 2
      empty <- usersTable # findByIdIn ([] :: Array Int)
      Array.length empty `shouldEqual` 0

    it "returns all records in the table" $ withUsersTable do
      _ <- usersTable # createMany
        [ { name: "Alice", email: "a@t.com", role: "admin" }
        , { name: "Bob", email: "b@t.com", role: "user" }
        ]
      all <- usersTable # findAll
      Array.length all `shouldEqual` 2

  describe "Filtering with operators" do
    it "compares with gt, gte, lt, lte" $ withUsersTable do
      _ <- usersTable # createMany
        [ { name: "Alice", email: "a@t.com", role: "admin" }
        , { name: "Bob", email: "b@t.com", role: "user" }
        , { name: "Carol", email: "c@t.com", role: "user" }
        ]
      all <- usersTable # findAll
      let
        id1 = case Array.head all of
          Just u -> u.id
          Nothing -> 0
      gtRows <- usersTable # findAllWhere { id: gt id1 }
      Array.length gtRows `shouldEqual` 2
      gteRows <- usersTable # findAllWhere { id: gte id1 }
      Array.length gteRows `shouldEqual` 3
      ltRows <- usersTable # findAllWhere { id: lt (id1 + 3) }
      Array.length ltRows `shouldEqual` 3
      lteRows <- usersTable # findAllWhere { id: lte id1 }
      Array.length lteRows `shouldEqual` 1

    it "excludes with ne" $ withUsersTable do
      _ <- usersTable # createMany
        [ { name: "Alice", email: "a@t.com", role: "admin" }
        , { name: "Bob", email: "b@t.com", role: "user" }
        , { name: "Carol", email: "c@t.com", role: "user" }
        ]
      rows <- usersTable # findAllWhere { role: ne "admin" }
      Array.length rows `shouldEqual` 2

    it "pattern-matches with like_ and ilike" $ withUsersTable do
      _ <- usersTable # createMany
        [ { name: "Alice", email: "a@t.com", role: "admin" }
        , { name: "Bob", email: "b@t.com", role: "user" }
        , { name: "Carol", email: "c@t.com", role: "user" }
        ]
      likeRows <- usersTable # findAllWhere { name: like_ "A%" }
      Array.length likeRows `shouldEqual` 1
      ilikeRows <- usersTable # findAllWhere { name: ilike "a%" }
      Array.length ilikeRows `shouldEqual` 1

    it "checks membership with inArray" $ withUsersTable do
      _ <- usersTable # createMany
        [ { name: "Alice", email: "a@t.com", role: "admin" }
        , { name: "Bob", email: "b@t.com", role: "user" }
        , { name: "Carol", email: "c@t.com", role: "mod" }
        ]
      rows <- usersTable # findAllWhere { role: inArray [ "admin", "mod" ] }
      Array.length rows `shouldEqual` 2

    it "combines conditions with or_" $ withUsersTable do
      _ <- usersTable # createMany
        [ { name: "Alice", email: "a@t.com", role: "admin" }
        , { name: "Bob", email: "b@t.com", role: "user" }
        , { name: "Carol", email: "c@t.com", role: "mod" }
        ]
      rows <- usersTable # findAllWhere { role: or_ (eq_ "admin") (eq_ "mod") }
      Array.length rows `shouldEqual` 2

    it "negates conditions with not_" $ withUsersTable do
      _ <- usersTable # createMany
        [ { name: "Alice", email: "a@t.com", role: "admin" }
        , { name: "Bob", email: "b@t.com", role: "user" }
        , { name: "Carol", email: "c@t.com", role: "user" }
        ]
      rows <- usersTable # findAllWhere { role: not_ (eq_ "admin") }
      Array.length rows `shouldEqual` 2

  describe "Updating and deleting" do
    it "updates rows matching a condition" $ withUsersTable do
      _ <- usersTable # createMany
        [ { name: "Alice", email: "a@t.com", role: "admin" }
        , { name: "Bob", email: "b@t.com", role: "user" }
        , { name: "Carol", email: "c@t.com", role: "user" }
        ]
      updated <- usersTable # updateWhere { role: "user" } { role: "member" }
      Array.length updated `shouldEqual` 2
      members <- usersTable # findBy @"role" "member"
      Array.length members `shouldEqual` 2

    it "deletes rows matching a condition" $ withUsersTable do
      _ <- usersTable # createMany
        [ { name: "Alice", email: "a@t.com", role: "admin" }
        , { name: "Bob", email: "b@t.com", role: "user" }
        , { name: "Carol", email: "c@t.com", role: "user" }
        ]
      deleted <- usersTable # deleteWhere { role: "user" }
      deleted `shouldEqual` 2
      remaining <- usersTable # count
      remaining `shouldEqual` 1

    it "deletes and returns the deleted rows" $ withUsersTable do
      _ <- usersTable # createMany
        [ { name: "Alice", email: "a@t.com", role: "admin" }
        , { name: "Bob", email: "b@t.com", role: "user" }
        , { name: "Carol", email: "c@t.com", role: "user" }
        ]
      deleted <- usersTable # deleteWhereReturning { role: "user" }
      Array.length deleted `shouldEqual` 2
      Array.sort (map _.name deleted) `shouldEqual` [ "Bob", "Carol" ]
      remaining <- usersTable # count
      remaining `shouldEqual` 1

    it "deletes everything" $ withUsersTable do
      _ <- usersTable # create { name: "Alice", email: "a@t.com", role: "admin" }
      _ <- usersTable # create { name: "Bob", email: "b@t.com", role: "user" }
      deleted <- usersTable # deleteAll
      deleted `shouldEqual` 2
      n <- usersTable # count
      n `shouldEqual` 0

  describe "Ordering and pagination" do
    it "orders results by a column" $ withUsersTable do
      _ <- usersTable # createMany
        [ { name: "Carol", email: "c@t.com", role: "user" }
        , { name: "Alice", email: "a@t.com", role: "admin" }
        , { name: "Bob", email: "b@t.com", role: "user" }
        ]
      asc <- usersTable # findOrdered @"name" Asc
      (map _.name asc) `shouldEqual` [ "Alice", "Bob", "Carol" ]
      desc <- usersTable # findOrdered @"name" Desc
      (map _.name desc) `shouldEqual` [ "Carol", "Bob", "Alice" ]

    it "filters, orders, and limits in one call" $ withUsersTable do
      _ <- usersTable # createMany
        [ { name: "Alice", email: "a@t.com", role: "user" }
        , { name: "Bob", email: "b@t.com", role: "user" }
        , { name: "Carol", email: "c@t.com", role: "user" }
        , { name: "Dave", email: "d@t.com", role: "user" }
        ]
      page1 <- usersTable # findWhereLimited @"name" { role: "user" } Asc { limit: 2, offset: 0 }
      (map _.name page1) `shouldEqual` [ "Alice", "Bob" ]
      page2 <- usersTable # findWhereLimited @"name" { role: "user" } Asc { limit: 2, offset: 2 }
      (map _.name page2) `shouldEqual` [ "Carol", "Dave" ]

    it "paginates forward with cursors" $ withUsersTable do
      _ <- usersTable # createMany
        [ { name: "Alice", email: "a@t.com", role: "admin" }
        , { name: "Bob", email: "b@t.com", role: "user" }
        , { name: "Carol", email: "c@t.com", role: "user" }
        , { name: "Dave", email: "d@t.com", role: "user" }
        , { name: "Eve", email: "e@t.com", role: "admin" }
        ]
      page1 <- usersTable # findFirst @"id" 2
      Array.length page1.items `shouldEqual` 2
      page1.hasMore `shouldEqual` true
      let
        lastId = case Array.last page1.items of
          Just u -> u.id
          Nothing -> 0
      page2 <- usersTable # findAfter @"id" lastId 2
      Array.length page2.items `shouldEqual` 2
      page2.hasMore `shouldEqual` true
      let
        lastId2 = case Array.last page2.items of
          Just u -> u.id
          Nothing -> 0
      page3 <- usersTable # findAfter @"id" lastId2 2
      Array.length page3.items `shouldEqual` 1
      page3.hasMore `shouldEqual` false

    it "paginates backward with cursors" $ withUsersTable do
      _ <- usersTable # createMany
        [ { name: "Alice", email: "a@t.com", role: "admin" }
        , { name: "Bob", email: "b@t.com", role: "user" }
        , { name: "Carol", email: "c@t.com", role: "user" }
        , { name: "Dave", email: "d@t.com", role: "user" }
        , { name: "Eve", email: "e@t.com", role: "admin" }
        ]
      all <- usersTable # findAll
      let
        lastUser = case Array.last all of
          Just u -> u
          Nothing -> { id: 0, name: "", email: "", active: true, role: "" }
      page <- usersTable # findBefore @"id" lastUser.id 2
      Array.length page.items `shouldEqual` 2
      page.hasMore `shouldEqual` true

    it "paginates with a filter applied" $ withUsersTable do
      _ <- usersTable # createMany
        [ { name: "Alice", email: "a@t.com", role: "admin" }
        , { name: "Bob", email: "b@t.com", role: "user" }
        , { name: "Carol", email: "c@t.com", role: "user" }
        , { name: "Dave", email: "d@t.com", role: "user" }
        , { name: "Eve", email: "e@t.com", role: "admin" }
        ]
      page1 <- usersTable # findFirstWhere @"id" { role: "user" } 2
      Array.length page1.items `shouldEqual` 2
      page1.hasMore `shouldEqual` true
      let
        lastId = case Array.last page1.items of
          Just u -> u.id
          Nothing -> 0
      page2 <- usersTable # findAfterWhere @"id" { role: "user" } lastId 2
      Array.length page2.items `shouldEqual` 1
      page2.hasMore `shouldEqual` false

  describe "Aggregations and checks" do
    it "counts rows, optionally with a filter" $ withUsersTable do
      n0 <- usersTable # count
      n0 `shouldEqual` 0
      _ <- usersTable # createMany
        [ { name: "Alice", email: "a@t.com", role: "admin" }
        , { name: "Bob", email: "b@t.com", role: "user" }
        , { name: "Carol", email: "c@t.com", role: "admin" }
        ]
      n3 <- usersTable # count
      n3 `shouldEqual` 3
      nAdmins <- usersTable # countWhere { role: "admin" }
      nAdmins `shouldEqual` 2

    it "checks whether a record exists" $ withUsersTable do
      created <- usersTable # create { name: "Alice", email: "a@t.com", role: "admin" }
      alice <- shouldBeJust created
      yes <- usersTable # exists alice.id
      yes `shouldEqual` true
      no <- usersTable # exists 99999
      no `shouldEqual` false
      yesWhere <- usersTable # existsWhere { name: "Alice", role: "admin" }
      yesWhere `shouldEqual` true
      noWhere <- usersTable # existsWhere { name: "Alice", role: "user" }
      noWhere `shouldEqual` false

    it "sums and averages a numeric column" $ withUsersTable do
      _ <- usersTable # createMany
        [ { name: "Alice", email: "a@t.com", role: "admin" }
        , { name: "Bob", email: "b@t.com", role: "user" }
        ]
      total <- usersTable # sumOf @"id"
      (total > 0.0) `shouldEqual` true
      emptySum <- usersTable # sumOfWhere @"id" { role: "nobody" }
      emptySum `shouldEqual` 0.0
      avg <- usersTable # avgOf @"id"
      isNothing avg `shouldEqual` false
      emptyAvg <- usersTable # avgOfWhere @"id" { role: "nobody" }
      isNothing emptyAvg `shouldEqual` true

    it "finds the min and max of a column" $ withUsersTable do
      _ <- usersTable # createMany
        [ { name: "Alice", email: "a@t.com", role: "admin" }
        , { name: "Bob", email: "b@t.com", role: "user" }
        , { name: "Carol", email: "c@t.com", role: "user" }
        ]
      minName <- usersTable # minOf @"name"
      minName `shouldEqual` (Just "Alice")
      maxName <- usersTable # maxOf @"name"
      maxName `shouldEqual` (Just "Carol")
      noMin <- usersTable # minOfWhere @"name" { role: "nobody" }
      isNothing noMin `shouldEqual` true

    it "lists distinct values of a column" $ withUsersTable do
      _ <- usersTable # createMany
        [ { name: "Alice", email: "a@t.com", role: "admin" }
        , { name: "Bob", email: "b@t.com", role: "user" }
        , { name: "Carol", email: "c@t.com", role: "user" }
        ]
      roles <- usersTable # findDistinct @"role"
      Array.sort roles `shouldEqual` [ "admin", "user" ]
      activeRoles <- usersTable # findDistinctWhere @"role" { active: true }
      Array.sort activeRoles `shouldEqual` [ "admin", "user" ]

  describe "Selecting specific columns" do
    it "fetches only the columns you need" $ withUsersTable do
      _ <- usersTable # create { name: "Alice", email: "a@t.com", role: "admin" }
      _ <- usersTable # create { name: "Bob", email: "b@t.com", role: "user" }
      _ <- usersTable # create { name: "Carol", email: "c@t.com", role: "user" }
      rows <- usersTable # selectFrom @"name, email"
      Array.length rows `shouldEqual` 3
      let
        first = case Array.head rows of
          Just r -> r
          Nothing -> { name: "", email: "" }
      first.name `shouldEqual` "Alice"
      first.email `shouldEqual` "a@t.com"
      filtered <- usersTable # selectFromWhere @"name" { role: "user" }
      Array.length filtered `shouldEqual` 2
      Array.sort (map _.name filtered) `shouldEqual` [ "Bob", "Carol" ]

    it "fetches one row with specific columns and a filter" $ withUsersTable do
      _ <- usersTable # create { name: "Alice", email: "a@t.com", role: "admin" }
      _ <- usersTable # create { name: "Bob", email: "b@t.com", role: "user" }
      found <- usersTable # selectOneFrom @"name, role"
      r <- shouldBeJust found
      r.name `shouldEqual` "Alice"
      r.role `shouldEqual` "admin"
      byName <- usersTable # selectOneFromWhere @"email" { name: "Bob" }
      r2 <- shouldBeJust byName
      r2.email `shouldEqual` "b@t.com"
      missing <- usersTable # selectOneFromWhere @"email" { name: "Nobody" }
      isNothing missing `shouldEqual` true

  describe "Relationships" do
    it "joins a child table to its parent (flat)" $ withPostsTable do
      _ <- usersTable # create { name: "Alice", email: "a@t.com", role: "admin" }
      _ <- usersTable # create { name: "Bob", email: "b@t.com", role: "user" }
      _ <- postsTable # create { title: "First Post", body: "Hello", user_id: 1 }
      _ <- postsTable # create { title: "Second Post", body: "World", user_id: 1 }
      _ <- postsTable # create { title: "Bob's Post", body: "Hi", user_id: 2 }
      rows <- findWith postsTable usersTable
      Array.length rows `shouldEqual` 3
      let
        r = case Array.head rows of
          Just x -> x
          Nothing -> { test_om_posts: { id: 0, title: "", body: "", user_id: 0 }, test_om_users: { id: 0, name: "", email: "", active: false, role: "" } }
      r.test_om_posts.title `shouldEqual` "First Post"
      r.test_om_users.name `shouldEqual` "Alice"

    it "finds a joined record by primary key" $ withPostsTable do
      _ <- usersTable # create { name: "Alice", email: "a@t.com", role: "admin" }
      _ <- postsTable # create { title: "My Post", body: "Content", user_id: 1 }
      found <- findByIdWith 1 postsTable usersTable
      r <- shouldBeJust found
      r.test_om_posts.title `shouldEqual` "My Post"
      r.test_om_users.name `shouldEqual` "Alice"

    it "joins with a filter" $ withPostsTable do
      _ <- usersTable # create { name: "Alice", email: "a@t.com", role: "admin" }
      _ <- usersTable # create { name: "Bob", email: "b@t.com", role: "user" }
      _ <- postsTable # create { title: "Post A", body: "A", user_id: 1 }
      _ <- postsTable # create { title: "Post B", body: "B", user_id: 2 }
      rows <- findWithWhere { user_id: 1 } postsTable usersTable
      Array.length rows `shouldEqual` 1
      let
        r = case Array.head rows of
          Just x -> x
          Nothing -> { test_om_posts: { id: 0, title: "", body: "", user_id: 0 }, test_om_users: { id: 0, name: "", email: "", active: false, role: "" } }
      r.test_om_posts.title `shouldEqual` "Post A"

    it "nests children under their parent" $ withPostsTable do
      _ <- usersTable # create { name: "Alice", email: "a@t.com", role: "admin" }
      _ <- usersTable # create { name: "Bob", email: "b@t.com", role: "user" }
      _ <- postsTable # create { title: "Post 1", body: "A", user_id: 1 }
      _ <- postsTable # create { title: "Post 2", body: "B", user_id: 1 }
      rows <- findIncluding @"posts" usersTable postsTable
      Array.length rows `shouldEqual` 2
      let
        alice = case Array.head rows of
          Just x -> x
          Nothing -> { id: 0, name: "", email: "", active: false, role: "", posts: [] }
      alice.name `shouldEqual` "Alice"
      Array.length alice.posts `shouldEqual` 2

    it "nests children for a single parent by id" $ withPostsTable do
      _ <- usersTable # create { name: "Alice", email: "a@t.com", role: "admin" }
      _ <- postsTable # create { title: "Post 1", body: "A", user_id: 1 }
      _ <- postsTable # create { title: "Post 2", body: "B", user_id: 1 }
      found <- findByIdIncluding @"posts" 1 usersTable postsTable
      r <- shouldBeJust found
      r.name `shouldEqual` "Alice"
      Array.length r.posts `shouldEqual` 2

    it "uses the join combinator to compose tables" $ withPostsTable do
      _ <- usersTable # create { name: "Alice", email: "a@t.com", role: "admin" }
      _ <- usersTable # create { name: "Bob", email: "b@t.com", role: "user" }
      _ <- postsTable # create { title: "Post 1", body: "A", user_id: 1 }
      _ <- postsTable # create { title: "Post 2", body: "B", user_id: 1 }
      _ <- postsTable # create { title: "Post 3", body: "C", user_id: 2 }
      rows <- (usersTable # join postsTable) # findAll
      Array.length rows `shouldEqual` 2
      let
        alice = case Array.head rows of
          Just x -> x
          Nothing -> { id: 0, name: "", email: "", active: false, role: "", test_om_posts: [] }
      alice.name `shouldEqual` "Alice"
      Array.length alice.test_om_posts `shouldEqual` 2

    it "joins multiple child tables at once" $ withPostsAndCommentsTable do
      _ <- usersTable # create { name: "Alice", email: "a@t.com", role: "admin" }
      _ <- postsTable # create { title: "Post 1", body: "A", user_id: 1 }
      _ <- postsTable # create { title: "Post 2", body: "B", user_id: 1 }
      _ <- commentsTable # create { text: "Nice!", user_id: 1 }
      rows <- (usersTable # join postsTable # join commentsTable) # findAll
      Array.length rows `shouldEqual` 1
      let
        r = case Array.head rows of
          Just x -> x
          Nothing -> { id: 0, name: "", email: "", active: false, role: "", test_om_posts: [], test_om_comments: [] }
      r.name `shouldEqual` "Alice"
      Array.length r.test_om_posts `shouldEqual` 2
      Array.length r.test_om_comments `shouldEqual` 1

  describe "Transactions" do
    it "commits multiple inserts atomically" $ withUsersTable do
      withTransaction do
        _ <- usersTable # create { name: "Alice", email: "a@t.com", role: "admin" }
        _ <- usersTable # create { name: "Bob", email: "b@t.com", role: "user" }
        pure unit
      n <- usersTable # count
      n `shouldEqual` 2

  describe "UUIDs and newtypes" do
    it "round-trips a UUID primary key through create/find/exists" $ withUuidTable do
      created <- uuidTable # create { label: "first" }
      row <- shouldBeJust created
      row.label `shouldEqual` "first"
      found <- uuidTable # findById row.id
      r2 <- shouldBeJust found
      r2.label `shouldEqual` "first"
      byCol <- uuidTable # findBy @"label" "first"
      Array.length byCol `shouldEqual` 1
      byId <- uuidTable # findOneBy @"id" row.id
      r3 <- shouldBeJust byId
      r3.label `shouldEqual` "first"
      yes <- uuidTable # exists row.id
      yes `shouldEqual` true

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

runOm :: TestOm -> Aff Unit
runOm om = do
  conn <- testConnection
  Om.runOm { postgresConnection: conn }
    { exception: \e -> throwError e
    , parseError: \errs -> throwError (Exception.error ("Parse error: " <> show errs))
    }
    om
  PG.end conn

withUsersTable :: TestOm -> Aff Unit
withUsersTable test = do
  conn <- testConnection
  _ <- PG.executeSimple createDDL conn
  Om.runOm { postgresConnection: conn }
    { exception: \e -> throwError e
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
      role TEXT NOT NULL
    )"""

withSettingsTable :: TestOm -> Aff Unit
withSettingsTable test = do
  conn <- testConnection
  _ <- PG.executeSimple createDDL conn
  Om.runOm { postgresConnection: conn }
    { exception: \e -> throwError e
    , parseError: \errs -> throwError (Exception.error ("Parse error: " <> show errs))
    }
    test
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

withUuidTable :: TestOm -> Aff Unit
withUuidTable test = do
  conn <- testConnection
  _ <- PG.executeSimple createDDL conn
  Om.runOm { postgresConnection: conn }
    { exception: \e -> throwError e
    , parseError: \errs -> throwError (Exception.error ("Parse error: " <> show errs))
    }
    test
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

withPostsTable :: TestOm -> Aff Unit
withPostsTable test = do
  conn <- testConnection
  _ <- PG.executeSimple createDDL conn
  Om.runOm { postgresConnection: conn }
    { exception: \e -> throwError e
    , parseError: \errs -> throwError (Exception.error ("Parse error: " <> show errs))
    }
    test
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

withPostsAndCommentsTable :: TestOm -> Aff Unit
withPostsAndCommentsTable test = do
  conn <- testConnection
  _ <- PG.executeSimple createDDL conn
  Om.runOm { postgresConnection: conn }
    { exception: \e -> throwError e
    , parseError: \errs -> throwError (Exception.error ("Parse error: " <> show errs))
    }
    test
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
