module Test.Sqlite.Main where

import Prelude

import Data.Date (canonicalDate)
import Data.DateTime (DateTime(..))
import Data.Enum (toEnum)
import Data.UUID as UUID
import JS.BigInt (BigInt)
import JS.BigInt as JS.BigInt
import Data.Number as Number
import Data.Maybe (Maybe(..), fromJust, isNothing)
import Data.Newtype (class Newtype, un)
import Data.Array as Array
import Data.Tuple.Nested ((/\))
import Data.Time (Time(..))
import Data.Time.Duration (Milliseconds(..))
import Effect (Effect)
import Effect.Aff (Aff, delay, forkAff, killFiber, launchAff_)
import Effect.Class (liftEffect)
import Effect.Exception (error)
import Effect.Ref as Ref
import Foreign (Foreign, unsafeToForeign)
import Partial.Unsafe (unsafePartial)
import Prim.Boolean (True)
import Test.Spec (Spec, around, before, describe, it)
import Control.Parallel (parSequence)
import Test.Spec.Assertions (shouldEqual, shouldSatisfy, expectError)
import Test.Spec.Reporter.Console (consoleReporter)
import Test.Spec.Runner (runSpec)
import Type.Function (type (#))
import Type.Proxy (Proxy(..))
import Test.Sqlite.TempDb (mkTempDbUrl, testBytes, uint8ArrayValues)
import Yoga.JSON (class ReadForeign, readImpl, unsafeStringify)
import Yoga.SQLite.SQLite as SQLite
import Yoga.SQLite.Schema

foreign import undefinedValue :: Foreign

-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
-- Table type definitions
-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

type UsersTable = Table "users"
  ( id :: Int # PrimaryKey # AutoIncrement
  , name :: String
  , email :: String # Unique
  , age :: Maybe Int
  )

usersTable :: Proxy UsersTable
usersTable = Proxy

type ConfigTable = Table "config"
  ( id :: Int # PrimaryKey # AutoIncrement
  , active :: SQLiteBool # Default True
  , role :: String # Default "user"
  , score :: Int # Default 0
  )

type EventsTable = Table "events"
  ( id :: Int # PrimaryKey # AutoIncrement
  , title :: String
  , metadata :: Json
  , created_at :: DateTime
  )

eventsTable :: Proxy EventsTable
eventsTable = Proxy

type NullableJsonTable = Table "nullable_json"
  ( id :: Int # PrimaryKey # AutoIncrement
  , metadata :: Maybe Json
  )

nullableJsonTable :: Proxy NullableJsonTable
nullableJsonTable = Proxy

type PostsTable = Table "posts"
  ( id :: Int # PrimaryKey # AutoIncrement
  , user_id :: Int # ForeignKey "users" References "id"
  , title :: String
  , body :: String
  )

postsTable :: Proxy PostsTable
postsTable = Proxy

type DocumentsTable = Table "documents"
  ( id :: Int # PrimaryKey # AutoIncrement
  , title :: String
  , body :: String
  , embedding :: F32Vector "3"
  )

documentsTable :: Proxy DocumentsTable
documentsTable = Proxy

type ArticlesTable = Table "articles"
  ( id :: Int # PrimaryKey # AutoIncrement
  , title :: String
  , body :: String
  )

articlesTable :: Proxy ArticlesTable
articlesTable = Proxy

type VDocsTable = Table "vdocs"
  ( id :: Int # PrimaryKey # AutoIncrement
  , title :: String
  , emb :: F32Vector "3"
  )

vDocsTable :: Proxy VDocsTable
vDocsTable = Proxy

type F64DocsTable = Table "f64docs"
  ( id :: Int # PrimaryKey # AutoIncrement
  , title :: String
  , embedding :: F64Vector "3"
  )

f64DocsTable :: Proxy F64DocsTable
f64DocsTable = Proxy

type BlobsTable = Table "blobs"
  ( id :: Int # PrimaryKey # AutoIncrement
  , body :: Blob
  )

blobsTable :: Proxy BlobsTable
blobsTable = Proxy

type RandomRowIdTable = Table "things"
  ( id :: Int # PrimaryKey # RandomRowId
  , name :: String
  )

type DateTimeTable = Table "datetimes"
  ( id :: Int # PrimaryKey # AutoIncrement
  , date_col :: SQLDate
  , time_col :: SQLTime
  , dt_col :: DateTime
  )

type UuidTable = Table "uuids"
  ( id :: Int # PrimaryKey # AutoIncrement
  , uuid_col :: SQLUUID
  )

type NullableEverythingTable = Table "nullable_everything"
  ( id :: Int # PrimaryKey # AutoIncrement
  , name :: Maybe String
  , age :: Maybe Int
  , score :: Maybe Number
  , active :: Maybe SQLiteBool
  )

type ScalarBindingsTable = Table "scalar_bindings"
  ( id :: Int # PrimaryKey # AutoIncrement
  , text_value :: String
  , int_value :: Int
  , real_value :: Number
  , bool_value :: SQLiteBool
  , datetime_value :: DateTime
  , nullable_value :: Maybe String
  )

scalarBindingsTable :: Proxy ScalarBindingsTable
scalarBindingsTable = Proxy

type BigIntBindingsTable = Table "bigint_bindings"
  ( id :: Int # PrimaryKey # AutoIncrement
  , value :: BigInt
  )

bigIntBindingsTable :: Proxy BigIntBindingsTable
bigIntBindingsTable = Proxy

newtype Code = Code String

derive instance Newtype Code _
derive newtype instance Eq Code
derive newtype instance Show Code
derive newtype instance SQLite.ToSQLiteValue Code

instance SQLiteTypeName Code where
  sqliteTypeName _ = "TEXT"

instance ReadForeign Code where
  readImpl = map Code <<< readImpl

type CodesTable = Table "codes"
  ( code :: Code # PrimaryKey
  )

type LinkedCodesTable = Table "linked_codes"
  ( id :: Int # PrimaryKey # AutoIncrement
  , code :: ForeignKey "codes" References "code" Code
  )

typedForeignKeyNewtypeSelectAll
  :: Q _
       (code :: Code, id :: Int)
       ()
       _
typedForeignKeyNewtypeSelectAll = from (Proxy :: Proxy LinkedCodesTable) # selectAll

-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
-- Type annotations prove correctness at compile time
-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

typedSelectAll
  :: Q _
       (age :: Maybe Int, email :: String, id :: Int, name :: String)
       ()
       _
typedSelectAll = from usersTable # selectAll

typedSelectCols
  :: Q _
       (name :: String, email :: String)
       ()
       _
typedSelectCols = from usersTable # select @"name, email"

typedSelectAlias
  :: Q _
       (name :: String, e :: String)
       ()
       _
typedSelectAlias = from usersTable # select @"name, email AS e"

typedWhere
  :: Q _
       (age :: Maybe Int, email :: String, id :: Int, name :: String)
       (id :: Int)
       _
typedWhere = from usersTable # selectAll # where_ @"id = $id"

typedWhereComplex
  :: Q _
       (age :: Maybe Int, email :: String, id :: Int, name :: String)
       (name :: String, age :: Int)
       _
typedWhereComplex = from usersTable # selectAll # where_ @"name = $name AND age > $age"

typedWhereStringLiteral
  :: Q _
       (age :: Maybe Int, email :: String, id :: Int, name :: String)
       (status :: String)
       _
typedWhereStringLiteral = from usersTable # selectAll # where_ @"name = $status AND email != 'test@example.com'"

typedInsert
  :: Q _ () () _
typedInsert = from usersTable # insert { name: "Alice", email: "alice@example.com", age: Nothing :: Maybe Int }

typedInsertOptional
  :: Q _ () () _
typedInsertOptional = from usersTable # insert { name: "Alice", email: "alice@example.com" }

typedInsertReturning
  :: Q _ (id :: Int, name :: String) () _
typedInsertReturning = from usersTable
  # insert { name: "Alice", email: "alice@example.com" }
  # returning @"id, name"

typedSet
  :: Q _ () () _
typedSet = from usersTable # set { name: "Bob" }

typedSetWhere
  :: Q _ () (id :: Int) _
typedSetWhere = from usersTable # set { name: "Bob" } # where_ @"id = $id"

typedDelete
  :: Q _ () (id :: Int) _
typedDelete = from usersTable # delete # where_ @"id = $id"

typedDeleteReturning
  :: Q _ (name :: String, email :: String) (id :: Int) _
typedDeleteReturning = from usersTable # delete # where_ @"id = $id" # returning @"name, email"

typedOrderBy
  :: Q _ (age :: Maybe Int, email :: String, id :: Int, name :: String) () _
typedOrderBy = from usersTable # selectAll # orderBy @"name"

typedOrderByDesc
  :: Q _ (age :: Maybe Int, email :: String, id :: Int, name :: String) () _
typedOrderByDesc = from usersTable # selectAll # orderBy @"name DESC, age ASC"

typedLimitOffset
  :: Q _ (age :: Maybe Int, email :: String, id :: Int, name :: String) () _
typedLimitOffset = from usersTable # selectAll # orderBy @"name" # limit @"10" # offset @"5"

typedUpsert
  :: Q _ () () _
typedUpsert = from usersTable
  # insert { name: "Alice", email: "alice@example.com", age: Nothing :: Maybe Int }
  # onConflictDoNothing @"email"

typedReturningAll
  :: Q _ (age :: Maybe Int, email :: String, id :: Int, name :: String) (id :: Int) _
typedReturningAll = from usersTable # delete # where_ @"id = $id" # returningAll

typedSelectDistinct
  :: Q _ (name :: String) () _
typedSelectDistinct = from usersTable # selectDistinct @"name"

typedGroupBy
  :: Q _ (name :: String, cnt :: Int) () _
typedGroupBy = from usersTable # select @"name, COUNT(*) AS cnt" # groupBy @"name"

typedNestedAggregate
  :: Q _ (max_age :: Int) () _
typedNestedAggregate = from usersTable # select @"COALESCE(MAX(age), -1) AS max_age"

typedHaving
  :: Q _ (name :: String, cnt :: Int) (minCount :: Int) _
typedHaving = from usersTable
  # select @"name, COUNT(*) AS cnt"
  # groupBy @"name"
  # having @"COUNT(*) > $minCount"

typedLikeWhere
  :: Q _ _ (title :: String) _
typedLikeWhere = from eventsTable # selectAll # where_ @"title LIKE $title"

-- JOIN tests
typedInnerJoin
  :: Q _ (name :: String, title :: String) () _
typedInnerJoin =
  from usersTable
    # innerJoin @"users.id = posts.user_id" postsTable
    # select @"users.name, posts.title"

typedLeftJoin
  :: Q _ (name :: String, title :: Maybe String) () _
typedLeftJoin =
  from usersTable
    # leftJoin @"users.id = posts.user_id" postsTable
    # select @"users.name, posts.title"

-- Set operations
typedUnion
  :: Q _ (name :: String) () _
typedUnion = do
  let q1 = from usersTable # select @"name"
  let q2 = from usersTable # select @"name"
  union q1 q2

typedUnionAll
  :: Q _ (name :: String) () _
typedUnionAll = do
  let q1 = from usersTable # select @"name"
  let q2 = from usersTable # select @"name"
  unionAll q1 q2

typedIntersect
  :: Q _ (name :: String) () _
typedIntersect = do
  let q1 = from usersTable # select @"name"
  let q2 = from usersTable # select @"name"
  intersect q1 q2

typedIntersectAll
  :: Q _ (name :: String) () _
typedIntersectAll = do
  let q1 = from usersTable # select @"name"
  let q2 = from usersTable # select @"name"
  intersectAll q1 q2

typedExcept
  :: Q _ (name :: String) () _
typedExcept = do
  let q1 = from usersTable # select @"name"
  let q2 = from usersTable # select @"name"
  except_ q1 q2

typedExceptAll
  :: Q _ (name :: String) () _
typedExceptAll = do
  let q1 = from usersTable # select @"name"
  let q2 = from usersTable # select @"name"
  exceptAll q1 q2

-- F32Vector / FTS compile-time assertions
typedDocumentsSelectAll
  :: Q _
       (body :: String, embedding :: F32Vector "3", id :: Int, title :: String)
       ()
       _
typedDocumentsSelectAll = from documentsTable # selectAll

typedMatchWhere
  :: Q _ _ (query :: String) _
typedMatchWhere = from articlesTable # selectAll # where_ @"body MATCH $query"

typedMatchTupleWhere
  :: Q _ _ (query :: String) _
typedMatchTupleWhere = from articlesTable # selectAll # where_ @"(title, body) MATCH $query"

typedSelectFtsScore
  :: Q _ (title :: String, score :: Number) (query :: String) _
typedSelectFtsScore =
  from articlesTable
    # select @"title, fts_score(title, body, $query) AS score"
    # where_ @"(title, body) MATCH $query"

typedOrderByRaw
  :: Q _ (title :: String, score :: Number) (query :: String) _
typedOrderByRaw =
  from articlesTable
    # select @"title, fts_score(title, body, $query) AS score"
    # where_ @"(title, body) MATCH $query"
    # orderByRaw @"score DESC"

typedWhereVectorDist
  :: Q _ _ (probe :: F32Vector "3", maxDist :: Number) _
typedWhereVectorDist = from vDocsTable
  # selectAll
  # where_ @"vector_distance_cos(emb, $probe) < $maxDist"

typedWhereVectorDistL2
  :: Q _ _ (probe :: F32Vector "3", maxDist :: Number) _
typedWhereVectorDistL2 = from vDocsTable
  # selectAll
  # where_ @"vector_distance_l2(emb, $probe) < $maxDist"

typedSelectVectorDistL2
  :: Q _ (title :: String, dist :: Number) (probe :: F32Vector "3") _
typedSelectVectorDistL2 = from vDocsTable
  # select @"title, vector_distance_l2(emb, $probe) AS dist"
  # where_ @"vector_distance_l2(emb, $probe) IS NOT NULL"

typedWhereFtsScore
  :: Q _ _ (query :: String, minScore :: Number) _
typedWhereFtsScore = from articlesTable
  # selectAll
  # where_ @"fts_score(title, body, $query) > $minScore"

typedFromRaw
  :: Q _ (title :: String, distance :: Number) (probe :: F32Vector "3", maxDist :: Number) _
typedFromRaw =
  fromRaw @"vector_top_k('idx_emb', $probe, 10) AS top JOIN docs ON docs.rowid = top.id"
    # selectRaw @"docs.title, top.distance" @(title :: String, distance :: Number)
    # whereRaw @"top.distance < $maxDist" @(probe :: F32Vector "3", maxDist :: Number)
    # orderByRaw @"top.distance ASC"

typedWhereRaw
  :: Q _ _ (x :: Int) _
typedWhereRaw = from usersTable # selectAll # whereRaw @"id IN (SELECT id FROM other)" @(x :: Int)

-- F64Vector compile-time: selectAll includes F64Vector column
typedF64DocsSelectAll
  :: Q _
       (embedding :: F64Vector "3", id :: Int, title :: String)
       ()
       _
typedF64DocsSelectAll = from f64DocsTable # selectAll

-- RandomRowId compile-time: insert excludes the id column
typedRandomRowIdInsert
  :: Q _ () () _
typedRandomRowIdInsert = from (Proxy :: Proxy RandomRowIdTable) # insert { name: "test" }

-- vector_distance_l2 in SELECT with alias compile-time
typedSelectDistL2Alias
  :: Q _ (title :: String, l2dist :: Number) (probe :: F32Vector "3") _
typedSelectDistL2Alias = from vDocsTable
  # select @"title, vector_distance_l2(emb, $probe) AS l2dist"
  # where_ @"vector_distance_l2(emb, $probe) IS NOT NULL"

-- VECTOR_DISTANCE_L2 uppercase variant compile-time
typedWhereVectorDistL2Upper
  :: Q _ _ (probe :: F32Vector "3", maxDist :: Number) _
typedWhereVectorDistL2Upper = from vDocsTable
  # selectAll
  # where_ @"VECTOR_DISTANCE_L2(emb, $probe) < $maxDist"

-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
-- Helper
-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

testDateTime :: DateTime
testDateTime = mkDateTime 2025 1 15 12 0 0

mkDateTime :: Int -> Int -> Int -> Int -> Int -> Int -> DateTime
mkDateTime y m d h mi s = unsafePartial do
  let year = fromJust (toEnum y)
  let month = fromJust (toEnum m)
  let day = fromJust (toEnum d)
  let hour = fromJust (toEnum h)
  let minute = fromJust (toEnum mi)
  let second = fromJust (toEnum s)
  let ms = fromJust (toEnum 0)
  DateTime (canonicalDate year month day) (Time hour minute second ms)

renderJson :: Json -> String
renderJson (Json value) = unsafeStringify value

-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
-- Spec
-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

setupConn :: Aff SQLite.Connection
setupConn = liftEffect $ SQLite.sqlite { url: ":memory:" }

withTempDb :: Aff SQLite.Connection
withTempDb = liftEffect do
  url <- mkTempDbUrl
  SQLite.sqlite { url }

spec :: Spec Unit
spec = before setupConn do
  describe "DDL generation" do
    it "generates SQLite CREATE TABLE" \_ -> do
      let result = createTableDDL @UsersTable
      result `shouldEqual` "CREATE TABLE users (age INTEGER, email TEXT NOT NULL UNIQUE, id INTEGER PRIMARY KEY AUTOINCREMENT, name TEXT NOT NULL)"

    it "generates DDL with defaults" \_ -> do
      let result = createTableDDL @ConfigTable
      result `shouldEqual` "CREATE TABLE config (active INTEGER NOT NULL DEFAULT 1, id INTEGER PRIMARY KEY AUTOINCREMENT, role TEXT NOT NULL DEFAULT 'user', score INTEGER NOT NULL DEFAULT 0)"

    it "uses wrapped SQLite type names inside ForeignKey" \_ -> do
      let result = createTableDDL @LinkedCodesTable
      result `shouldEqual` "CREATE TABLE linked_codes (code TEXT NOT NULL REFERENCES codes(code), id INTEGER PRIMARY KEY AUTOINCREMENT)"

    it "derives BLOB columns from Blob" \_ -> do
      let result = createTableDDL @BlobsTable
      result `shouldEqual` "CREATE TABLE blobs (body BLOB NOT NULL, id INTEGER PRIMARY KEY AUTOINCREMENT)"

  describe "SQL builder output" do
    it "SELECT *" \_ -> do
      toSQL typedSelectAll `shouldEqual` "SELECT * FROM users"

    it "SELECT columns" \_ -> do
      toSQL typedSelectCols `shouldEqual` "SELECT name, email FROM users"

    it "SELECT with alias" \_ -> do
      toSQL typedSelectAlias `shouldEqual` "SELECT name, email AS e FROM users"

    it "WHERE clause" \_ -> do
      toSQL typedWhere `shouldEqual` "SELECT * FROM users WHERE id = $id"

    it "complex WHERE" \_ -> do
      toSQL typedWhereComplex `shouldEqual` "SELECT * FROM users WHERE name = $name AND age > $age"

    it "INSERT" \_ -> do
      toSQL typedInsert `shouldEqual` "INSERT INTO users (age, email, name) VALUES (?1, ?2, ?3)"

    it "INSERT RETURNING" \_ -> do
      toSQL typedInsertReturning `shouldEqual` "INSERT INTO users (email, name) VALUES (?1, ?2) RETURNING id, name"

    it "UPDATE SET" \_ -> do
      toSQL typedSet `shouldEqual` "UPDATE users SET name = ?1"

    it "UPDATE SET WHERE" \_ -> do
      toSQL typedSetWhere `shouldEqual` "UPDATE users SET name = ?1 WHERE id = $id"

    it "DELETE WHERE" \_ -> do
      toSQL typedDelete `shouldEqual` "DELETE FROM users WHERE id = $id"

    it "ON CONFLICT DO NOTHING" \_ -> do
      toSQL typedUpsert `shouldEqual` "INSERT INTO users (age, email, name) VALUES (?1, ?2, ?3) ON CONFLICT (email) DO NOTHING"

    it "ORDER BY" \_ -> do
      toSQL typedOrderBy `shouldEqual` "SELECT * FROM users ORDER BY name"

    it "ORDER BY multiple" \_ -> do
      toSQL typedOrderByDesc `shouldEqual` "SELECT * FROM users ORDER BY name DESC, age ASC"

    it "LIMIT OFFSET" \_ -> do
      toSQL typedLimitOffset `shouldEqual` "SELECT * FROM users ORDER BY name LIMIT 10 OFFSET 5"

    it "SELECT DISTINCT" \_ -> do
      toSQL typedSelectDistinct `shouldEqual` "SELECT DISTINCT name FROM users"

    it "GROUP BY with COUNT" \_ -> do
      toSQL typedGroupBy `shouldEqual` "SELECT name, COUNT(*) AS cnt FROM users GROUP BY name"

    it "HAVING" \_ -> do
      toSQL typedHaving `shouldEqual` "SELECT name, COUNT(*) AS cnt FROM users GROUP BY name HAVING COUNT(*) > $minCount"

    it "INNER JOIN" \_ -> do
      toSQL typedInnerJoin `shouldEqual` "SELECT users.name, posts.title FROM users INNER JOIN posts ON users.id = posts.user_id"

    it "LEFT JOIN" \_ -> do
      toSQL typedLeftJoin `shouldEqual` "SELECT users.name, posts.title FROM users LEFT JOIN posts ON users.id = posts.user_id"

    it "UNION" \_ -> do
      toSQL typedUnion `shouldEqual` "SELECT name FROM users UNION SELECT name FROM users"

    it "UNION ALL" \_ -> do
      toSQL typedUnionAll `shouldEqual` "SELECT name FROM users UNION ALL SELECT name FROM users"

    it "INTERSECT" \_ -> do
      toSQL typedIntersect `shouldEqual` "SELECT name FROM users INTERSECT SELECT name FROM users"

    it "INTERSECT ALL" \_ -> do
      toSQL typedIntersectAll `shouldEqual` "SELECT name FROM users INTERSECT ALL SELECT name FROM users"

    it "EXCEPT" \_ -> do
      toSQL typedExcept `shouldEqual` "SELECT name FROM users EXCEPT SELECT name FROM users"

    it "EXCEPT ALL" \_ -> do
      toSQL typedExceptAll `shouldEqual` "SELECT name FROM users EXCEPT ALL SELECT name FROM users"

    it "RETURNING ALL" \_ -> do
      toSQL typedReturningAll `shouldEqual` "DELETE FROM users WHERE id = $id RETURNING *"

    it "WHERE MATCH" \_ -> do
      toSQL typedMatchWhere `shouldEqual` "SELECT * FROM articles WHERE body MATCH $query"

    it "WHERE tuple MATCH" \_ -> do
      toSQL typedMatchTupleWhere `shouldEqual` "SELECT * FROM articles WHERE (title, body) MATCH $query"

    it "select with fts_score" \_ -> do
      toSQL typedSelectFtsScore `shouldEqual` "SELECT title, fts_score(title, body, $query) AS score FROM articles WHERE (title, body) MATCH $query"

    it "orderByRaw" \_ -> do
      toSQL typedOrderByRaw `shouldEqual` "SELECT title, fts_score(title, body, $query) AS score FROM articles WHERE (title, body) MATCH $query ORDER BY score DESC"

    it "fromRaw with vector_top_k" \_ -> do
      toSQL typedFromRaw `shouldEqual` "SELECT docs.title, top.distance FROM vector_top_k('idx_emb', $probe, 10) AS top JOIN docs ON docs.rowid = top.id WHERE top.distance < $maxDist ORDER BY top.distance ASC"

    it "whereRaw" \_ -> do
      toSQL typedWhereRaw `shouldEqual` "SELECT * FROM users WHERE id IN (SELECT id FROM other)"

    it "where_ with vector_distance_cos multi-arg" \_ -> do
      toSQL typedWhereVectorDist `shouldEqual` "SELECT * FROM vdocs WHERE vector_distance_cos(emb, $probe) < $maxDist"

    it "where_ with fts_score multi-arg" \_ -> do
      toSQL typedWhereFtsScore `shouldEqual` "SELECT * FROM articles WHERE fts_score(title, body, $query) > $minScore"

    it "vector32 SQL literal" \_ -> do
      vector32 [1.0, 2.0, 3.0] `shouldEqual` "vector32('[1.0, 2.0, 3.0]')"

  describe "Turso DDL helpers" do
    it "createTableDDL with F32Vector" \_ -> do
      let result = createTableDDL @DocumentsTable
      result `shouldEqual` "CREATE TABLE documents (body TEXT NOT NULL, embedding F32_BLOB(3) NOT NULL, id INTEGER PRIMARY KEY AUTOINCREMENT, title TEXT NOT NULL)"

    it "createVectorIndex" \_ -> do
      let result = createVectorIndex @"idx_emb" @"documents" @"embedding" @"metric=cosine"
      result `shouldEqual` "CREATE INDEX idx_emb ON documents (libsql_vector_idx(embedding, 'metric=cosine'))"

    it "createFTSIndex" \_ -> do
      let result = createFTSIndex @"idx_fts" @"articles" @"title, body"
      result `shouldEqual` "CREATE INDEX idx_fts ON articles USING fts (title, body)"

  describe "Execution against in-memory DB" do
    it "creates table and inserts data" \conn -> do
      SQLite.executeSimple (SQLite.SQL (createTableDDL @UsersTable)) conn # void
      let q = from usersTable # insert { name: "Alice", email: "alice@example.com", age: Just 30 }
      runExecute conn {} q # void
      rows <- runQuery conn {} (from usersTable # selectAll)
      (rows :: Array { id :: Int, name :: String, email :: String, age :: Maybe Int }) `shouldEqual`
        [ { id: 1, name: "Alice", email: "alice@example.com", age: Just 30 } ]

    it "inserts and selects with named params" \conn -> do
      SQLite.executeSimple (SQLite.SQL (createTableDDL @UsersTable)) conn # void
      let q = from usersTable # insert { name: "Bob", email: "bob@example.com" }
      runExecute conn {} q # void
      rows <- runQuery conn { name: "Bob" } (from usersTable # selectAll # where_ @"name = $name")
      (rows :: Array { id :: Int, name :: String, email :: String, age :: Maybe Int }) `shouldEqual`
        [ { id: 1, name: "Bob", email: "bob@example.com", age: Nothing } ]

    it "updates rows" \conn -> do
      SQLite.executeSimple (SQLite.SQL (createTableDDL @UsersTable)) conn # void
      runExecute conn {} (from usersTable # insert { name: "Alice", email: "a@b.com" }) # void
      runExecute conn { id: 1 } (from usersTable # set { name: "Updated" } # where_ @"id = $id") # void
      rows <- runQuery conn {} (from usersTable # selectAll)
      let names = map (_.name) (rows :: Array { id :: Int, name :: String, email :: String, age :: Maybe Int })
      names `shouldEqual` ["Updated"]

    it "deletes rows" \conn -> do
      SQLite.executeSimple (SQLite.SQL (createTableDDL @UsersTable)) conn # void
      runExecute conn {} (from usersTable # insert { name: "Alice", email: "a@b.com" }) # void
      runExecute conn {} (from usersTable # insert { name: "Bob", email: "b@c.com" }) # void
      runExecute conn { id: 1 } (from usersTable # delete # where_ @"id = $id") # void
      rows <- runQuery conn {} (from usersTable # selectAll)
      let names = map (_.name) (rows :: Array { id :: Int, name :: String, email :: String, age :: Maybe Int })
      names `shouldEqual` ["Bob"]

    it "transactions commit" \_ -> do
      conn <- withTempDb
      SQLite.executeSimple (SQLite.SQL (createTableDDL @UsersTable)) conn # void
      txn <- SQLite.begin conn
      runExecuteTx txn {} (from usersTable # insert { name: "TxUser", email: "tx@test.com" }) # void
      SQLite.commit txn
      rows <- runQuery conn {} (from usersTable # selectAll)
      let names = map (_.name) (rows :: Array { id :: Int, name :: String, email :: String, age :: Maybe Int })
      names `shouldEqual` ["TxUser"]
      SQLite.close conn # liftEffect

    it "transactions rollback" \_ -> do
      conn <- withTempDb
      SQLite.executeSimple (SQLite.SQL (createTableDDL @UsersTable)) conn # void
      txn <- SQLite.begin conn
      runExecuteTx txn {} (from usersTable # insert { name: "Ghost", email: "ghost@test.com" }) # void
      SQLite.rollback txn
      rows <- runQuery conn {} (from usersTable # selectAll)
      let names = map (_.name) (rows :: Array { id :: Int, name :: String, email :: String, age :: Maybe Int })
      names `shouldEqual` []
      SQLite.close conn # liftEffect

    it "rolls back a cancelled transaction and leaves the connection usable" \_ -> do
      conn <- withTempDb
      SQLite.executeSimple (SQLite.SQL (createTableDDL @UsersTable)) conn # void
      wrote <- liftEffect $ Ref.new false
      fiber <- forkAff $ SQLite.transaction
        (\txn -> do
          runExecuteTx txn {}
            (from usersTable # insert { name: "Cancelled", email: "cancelled@test.com" })
            # void
          liftEffect $ Ref.write true wrote
          delay (Milliseconds 10000.0)
        )
        conn
      delay (Milliseconds 50.0)
      didWrite <- liftEffect $ Ref.read wrote
      didWrite `shouldEqual` true
      killFiber (error "cancel transaction") fiber
      rows <- runQuery conn {} (from usersTable # selectAll)
      let names = map (_.name) (rows :: Array { id :: Int, name :: String, email :: String, age :: Maybe Int })
      names `shouldEqual` []
      SQLite.executeSimple
        (SQLite.SQL "INSERT INTO users (name, email) VALUES ('Healthy', 'healthy@test.com')")
        conn
        # void
      healthyRows <- runQuery conn {} (from usersTable # selectAll)
      map (_.name) (healthyRows :: Array { id :: Int, name :: String, email :: String, age :: Maybe Int })
        `shouldEqual` [ "Healthy" ]
      SQLite.close conn # liftEffect

    it "queryOne returns Maybe" \conn -> do
      SQLite.executeSimple (SQLite.SQL (createTableDDL @UsersTable)) conn # void
      runExecute conn {} (from usersTable # insert { name: "Solo", email: "solo@test.com" }) # void
      result <- runQueryOne conn { name: "Solo" } (from usersTable # selectAll # where_ @"name = $name")
      let name = map (_.name) (result :: Maybe { id :: Int, name :: String, email :: String, age :: Maybe Int })
      name `shouldEqual` Just "Solo"
      missing <- runQueryOne conn { name: "Nobody" } (from usersTable # selectAll # where_ @"name = $name")
      (missing :: Maybe { id :: Int, name :: String, email :: String, age :: Maybe Int }) `shouldEqual` Nothing

    it "ON CONFLICT DO NOTHING" \conn -> do
      SQLite.executeSimple (SQLite.SQL (createTableDDL @UsersTable)) conn # void
      runExecute conn {} (from usersTable # insert { name: "Alice", email: "a@b.com" }) # void
      runExecute conn {} (from usersTable # insert { name: "Alice2", email: "a@b.com" } # onConflictDoNothing @"email") # void
      rows <- runQuery conn {} (from usersTable # selectAll)
      let names = map (_.name) (rows :: Array { id :: Int, name :: String, email :: String, age :: Maybe Int })
      names `shouldEqual` ["Alice"]

    it "INNER JOIN execution" \conn -> do
      SQLite.executeSimple (SQLite.SQL (createTableDDL @UsersTable)) conn # void
      SQLite.executeSimple (SQLite.SQL (createTableDDL @PostsTable)) conn # void
      runExecute conn {} (from usersTable # insert { name: "Alice", email: "a@b.com" }) # void
      SQLite.execute (SQLite.SQL "INSERT INTO posts (user_id, title, body) VALUES (?1, ?2, ?3)") (map SQLite.toSQLiteValue ["1", "Hello", "World"]) conn # void
      rows <- runQuery conn {}
        ( from usersTable
            # innerJoin @"users.id = posts.user_id" postsTable
            # select @"users.name, posts.title"
        )
      (rows :: Array { name :: String, title :: String }) `shouldEqual`
        [ { name: "Alice", title: "Hello" } ]

    it "F32Vector round-trip" \conn -> do
      SQLite.executeSimple (SQLite.SQL (createTableDDL @DocumentsTable)) conn # void
      let vec = f32Vector @"3" [1.0, 2.0, 3.0]
      runExecute conn {} (from documentsTable # insert { title: "test", body: "hello", embedding: vec }) # void
      rows <- runQuery conn {} (from documentsTable # selectAll)
      let result = map (\r -> unF32Vector r.embedding) (rows :: Array { id :: Int, title :: String, body :: String, embedding :: F32Vector "3" })
      result `shouldEqual` [[1.0, 2.0, 3.0]]

    it "F64Vector round-trip" \conn -> do
      SQLite.executeSimple (SQLite.SQL (createTableDDL @F64DocsTable)) conn # void
      let vec = f64Vector @"3" [1.0, 2.0, 3.0]
      runExecute conn {} (from f64DocsTable # insert { title: "test", embedding: vec }) # void
      rows <- runQuery conn {} (from f64DocsTable # selectAll)
      let result = map (\r -> unF64Vector r.embedding) (rows :: Array { id :: Int, title :: String, embedding :: F64Vector "3" })
      result `shouldEqual` [[1.0, 2.0, 3.0]]

    it "round-trips a sliced Uint8Array as one BLOB" \conn -> do
      SQLite.executeSimple (SQLite.SQL (createTableDDL @BlobsTable)) conn # void
      runExecute conn {} (from blobsTable # insert { body: blobFromUint8Array testBytes }) # void
      rows <- runQuery conn {} (from blobsTable # selectAll)
      let values = map (uint8ArrayValues <<< blobToUint8Array <<< _.body) (rows :: Array { id :: Int, body :: Blob })
      values `shouldEqual` [ [ 0, 1, 2, 127, 128, 255 ] ]

    it "columnTypes populated after query" \conn -> do
      SQLite.executeSimple (SQLite.SQL (createTableDDL @UsersTable)) conn # void
      runExecute conn {} (from usersTable # insert { name: "Alice", email: "a@b.com", age: Just 30 }) # void
      result <- SQLite.querySimple (SQLite.SQL "SELECT * FROM users") conn
      Array.length result.columnTypes `shouldEqual` Array.length result.columns

    it "keeps a column named length, which a libSQL row hides" \conn -> do
      SQLite.executeSimple (SQLite.SQL "CREATE TABLE notes (pitch TEXT, length INTEGER)") conn # void
      SQLite.executeSimple (SQLite.SQL "INSERT INTO notes VALUES ('C4', 8)") conn # void
      result <- SQLite.querySimple (SQLite.SQL "SELECT * FROM notes") conn
      unsafeStringify result.rows `shouldEqual` """[{"pitch":"C4","length":8}]"""
      one <- SQLite.queryOne (SQLite.SQL "SELECT * FROM notes") [] conn
      map unsafeStringify one `shouldEqual` Just """{"pitch":"C4","length":8}"""

    it "batch inserts atomically" \conn -> do
      SQLite.executeSimple (SQLite.SQL (createTableDDL @UsersTable)) conn # void
      results <- SQLite.batch SQLite.Write
        [ { sql: "INSERT INTO users (name, email) VALUES (?1, ?2)", args: map SQLite.toSQLiteValue ["Alice", "a@b.com"] }
        , { sql: "INSERT INTO users (name, email) VALUES (?1, ?2)", args: map SQLite.toSQLiteValue ["Bob", "b@c.com"] }
        ]
        conn
      Array.length results `shouldEqual` 2
      rows <- runQuery conn {} (from usersTable # selectAll # orderBy @"id")
      let names = map (_.name) (rows :: Array { id :: Int, name :: String, email :: String, age :: Maybe Int })
      names `shouldEqual` ["Alice", "Bob"]

    it "executeMultiple with multi-statement SQL" \conn -> do
      SQLite.executeMultiple
        ( createTableDDL @UsersTable <> "; INSERT INTO users (name, email) VALUES ('Alice', 'a@b.com'); INSERT INTO users (name, email) VALUES ('Bob', 'b@c.com')"
        )
        conn
      rows <- runQuery conn {} (from usersTable # selectAll # orderBy @"id")
      let names = map (_.name) (rows :: Array { id :: Int, name :: String, email :: String, age :: Maybe Int })
      names `shouldEqual` ["Alice", "Bob"]

    it "beginWithMode Read succeeds for read-only queries" \_ -> do
      conn <- withTempDb
      SQLite.executeSimple (SQLite.SQL (createTableDDL @UsersTable)) conn # void
      runExecute conn {} (from usersTable # insert { name: "Alice", email: "a@b.com" }) # void
      txn <- SQLite.beginWithMode SQLite.Read conn
      result <- SQLite.txQuery (SQLite.SQL "SELECT * FROM users") [] txn
      Array.length result.rows `shouldEqual` 1
      SQLite.commit txn
      SQLite.close conn # liftEffect

    it "txClose does not throw" \_ -> do
      conn <- withTempDb
      SQLite.executeSimple (SQLite.SQL (createTableDDL @UsersTable)) conn # void
      txn <- SQLite.begin conn
      runExecuteTx txn {} (from usersTable # insert { name: "Alice", email: "a@b.com" }) # void
      SQLite.commit txn
      SQLite.txClose txn # liftEffect
      SQLite.close conn # liftEffect

    it "txBatch executes multiple statements in transaction" \_ -> do
      conn <- withTempDb
      SQLite.executeSimple (SQLite.SQL (createTableDDL @UsersTable)) conn # void
      txn <- SQLite.begin conn
      results <- SQLite.txBatch
        [ { sql: "INSERT INTO users (name, email) VALUES (?1, ?2)", args: map SQLite.toSQLiteValue ["Alice", "a@b.com"] }
        , { sql: "INSERT INTO users (name, email) VALUES (?1, ?2)", args: map SQLite.toSQLiteValue ["Bob", "b@c.com"] }
        ]
        txn
      SQLite.commit txn
      Array.length results `shouldEqual` 2
      rows <- runQuery conn {} (from usersTable # selectAll # orderBy @"id")
      let names = map (_.name) (rows :: Array { id :: Int, name :: String, email :: String, age :: Maybe Int })
      names `shouldEqual` ["Alice", "Bob"]
      SQLite.close conn # liftEffect

    it "txExecuteMultiple runs multi-statement SQL in transaction" \_ -> do
      conn <- withTempDb
      SQLite.executeSimple (SQLite.SQL (createTableDDL @UsersTable)) conn # void
      txn <- SQLite.begin conn
      SQLite.txExecuteMultiple "INSERT INTO users (name, email) VALUES ('Alice', 'a@b.com'); INSERT INTO users (name, email) VALUES ('Bob', 'b@c.com')" txn
      SQLite.commit txn
      rows <- runQuery conn {} (from usersTable # selectAll # orderBy @"id")
      let names = map (_.name) (rows :: Array { id :: Int, name :: String, email :: String, age :: Maybe Int })
      names `shouldEqual` ["Alice", "Bob"]
      SQLite.close conn # liftEffect

    it "closed returns false when open, true after close" \_ -> do
      conn <- withTempDb
      before_ <- SQLite.closed conn # liftEffect
      before_ `shouldEqual` false
      SQLite.close conn # liftEffect
      after_ <- SQLite.closed conn # liftEffect
      after_ `shouldEqual` true

    it "protocol returns file for file-backed DB" \_ -> do
      conn <- withTempDb
      p <- SQLite.protocol conn # liftEffect
      p `shouldEqual` "file"
      SQLite.close conn # liftEffect

    it "empty batch returns empty array" \conn -> do
      results <- SQLite.batch SQLite.Write [] conn
      Array.length results `shouldEqual` 0

    it "txClosed reflects transaction state" \_ -> do
      conn <- withTempDb
      SQLite.executeSimple (SQLite.SQL (createTableDDL @UsersTable)) conn # void
      txn <- SQLite.begin conn
      before_ <- SQLite.txClosed txn # liftEffect
      before_ `shouldEqual` false
      SQLite.commit txn
      after_ <- SQLite.txClosed txn # liftEffect
      after_ `shouldEqual` true
      SQLite.close conn # liftEffect

    it "Maybe SQLiteValue passes null for Nothing" \conn -> do
      SQLite.executeSimple (SQLite.SQL (createTableDDL @UsersTable)) conn # void
      SQLite.execute
        (SQLite.SQL "INSERT INTO users (name, email, age) VALUES (?1, ?2, ?3)")
        [ SQLite.toSQLiteValue "Alice"
        , SQLite.toSQLiteValue "a@b.com"
        , SQLite.toSQLiteValue (Nothing :: Maybe Int)
        ]
        conn # void
      rows <- runQuery conn {} (from usersTable # selectAll)
      let ages = map (_.age) (rows :: Array { id :: Int, name :: String, email :: String, age :: Maybe Int })
      ages `shouldEqual` [Nothing]

    it "SQLiteBool as SQLiteValue" \conn -> do
      SQLite.executeSimple (SQLite.SQL (createTableDDL @ConfigTable)) conn # void
      SQLite.execute
        (SQLite.SQL "INSERT INTO config (active) VALUES (?1)")
        [ SQLite.toSQLiteValue (SQLiteBool false) ]
        conn # void
      rows <- runQuery conn {} (from (Proxy :: Proxy ConfigTable) # selectAll)
      let actives = map (\r -> r.active) (rows :: Array { id :: Int, active :: SQLiteBool, role :: String, score :: Int })
      actives `shouldEqual` [SQLiteBool false]

    it "RandomRowId column excluded from typed insert" \conn -> do
      SQLite.executeSimple (SQLite.SQL (createTableDDL @RandomRowIdTable)) conn # void
      runExecute conn {} (from (Proxy :: Proxy RandomRowIdTable) # insert { name: "hello" }) # void
      rows <- runQuery conn {} (from (Proxy :: Proxy RandomRowIdTable) # select @"name")
      let names = map (_.name) (rows :: Array { name :: String })
      names `shouldEqual` ["hello"]

    it "DateTime as SQLiteValue in batch" \conn -> do
      SQLite.executeSimple (SQLite.SQL (createTableDDL @EventsTable)) conn # void
      SQLite.execute
        (SQLite.SQL "INSERT INTO events (title, metadata, created_at) VALUES (?1, ?2, ?3)")
        [ SQLite.toSQLiteValue "test"
        , SQLite.toSQLiteValue "{}"
        , SQLite.toSQLiteValue testDateTime
        ]
        conn # void
      rows <- runQuery conn {} (from eventsTable # selectAll)
      Array.length rows `shouldEqual` 1

  describe "DDL RANDOM ROWID" do
    it "generates DDL with RANDOM ROWID suffix" \_ -> do
      let result = createTableDDL @RandomRowIdTable
      result `shouldEqual` "CREATE TABLE things (id INTEGER NOT NULL PRIMARY KEY, name TEXT NOT NULL) RANDOM ROWID"

  describe "DDL F64Vector" do
    it "createTableDDL with F64Vector" \_ -> do
      let result = createTableDDL @F64DocsTable
      result `shouldEqual` "CREATE TABLE f64docs (embedding F64_BLOB(3) NOT NULL, id INTEGER PRIMARY KEY AUTOINCREMENT, title TEXT NOT NULL)"

  describe "Type-level vector_distance_l2" do
    it "where_ with vector_distance_l2 multi-arg" \_ -> do
      toSQL typedWhereVectorDistL2 `shouldEqual` "SELECT * FROM vdocs WHERE vector_distance_l2(emb, $probe) < $maxDist"

    it "select with vector_distance_l2 alias" \_ -> do
      toSQL typedSelectVectorDistL2 `shouldEqual` "SELECT title, vector_distance_l2(emb, $probe) AS dist FROM vdocs WHERE vector_distance_l2(emb, $probe) IS NOT NULL"

    it "VECTOR_DISTANCE_L2 uppercase" \_ -> do
      toSQL typedWhereVectorDistL2Upper `shouldEqual` "SELECT * FROM vdocs WHERE VECTOR_DISTANCE_L2(emb, $probe) < $maxDist"

    it "vector_distance_l2 with custom alias" \_ -> do
      toSQL typedSelectDistL2Alias `shouldEqual` "SELECT title, vector_distance_l2(emb, $probe) AS l2dist FROM vdocs WHERE vector_distance_l2(emb, $probe) IS NOT NULL"

  describe "Compile-time golden tests" do
    it "F64Vector in selectAll result type" \_ -> do
      toSQL typedF64DocsSelectAll `shouldEqual` "SELECT * FROM f64docs"

    it "RandomRowId insert excludes id" \_ -> do
      toSQL typedRandomRowIdInsert `shouldEqual` "INSERT INTO things (name) VALUES (?1)"

    it "ForeignKey wrapped newtype survives selectAll typing" \_ -> do
      toSQL typedForeignKeyNewtypeSelectAll `shouldEqual` "SELECT * FROM linked_codes"

  describe "How to bind values consistently" do
    it "uses the same scalar encoding for positional, batch, and migrate statements" \conn -> do
      SQLite.executeSimple (SQLite.SQL (createTableDDL @ScalarBindingsTable)) conn # void
      let dt1 = mkDateTime 2024 1 2 3 4 5
      let dt2 = mkDateTime 2024 2 3 4 5 6
      let dt3 = mkDateTime 2024 3 4 5 6 7
      SQLite.execute
        (SQLite.SQL "INSERT INTO scalar_bindings (text_value, int_value, real_value, bool_value, datetime_value, nullable_value) VALUES (?1, ?2, ?3, ?4, ?5, ?6)")
        [ SQLite.toSQLiteValue "positional"
        , SQLite.toSQLiteValue 42
        , SQLite.toSQLiteValue 1.25
        , SQLite.toSQLiteValue true
        , SQLite.toSQLiteValue dt1
        , SQLite.toSQLiteValue (Just (Just "nested") :: Maybe (Maybe String))
        ]
        conn # void
      SQLite.batch SQLite.Write
        [ { sql: "INSERT INTO scalar_bindings (text_value, int_value, real_value, bool_value, datetime_value, nullable_value) VALUES (?1, ?2, ?3, ?4, ?5, ?6)"
          , args:
              [ SQLite.toSQLiteValue "batch"
              , SQLite.toSQLiteValue (-7)
              , SQLite.toSQLiteValue 2.5
              , SQLite.toSQLiteValue false
              , SQLite.toSQLiteValue dt2
              , SQLite.toSQLiteValue (Nothing :: Maybe String)
              ]
          }
        ]
        conn # void
      SQLite.migrate
        [ { sql: "INSERT INTO scalar_bindings (text_value, int_value, real_value, bool_value, datetime_value, nullable_value) VALUES (?1, ?2, ?3, ?4, ?5, ?6)"
          , args:
              [ SQLite.toSQLiteValue "migrate"
              , SQLite.toSQLiteValue 0
              , SQLite.toSQLiteValue (-3.75)
              , SQLite.toSQLiteValue true
              , SQLite.toSQLiteValue dt3
              , SQLite.toSQLiteValue (Just "value")
              ]
          }
        ]
        conn # void
      rows <- runQuery conn {} (from scalarBindingsTable # selectAll # orderBy @"id")
      let actual = rows :: Array
            { id :: Int
            , text_value :: String
            , int_value :: Int
            , real_value :: Number
            , bool_value :: SQLiteBool
            , datetime_value :: DateTime
            , nullable_value :: Maybe String
            }
      map (_.text_value) actual `shouldEqual` ["positional", "batch", "migrate"]
      map (_.bool_value) actual `shouldEqual` [SQLiteBool true, SQLiteBool false, SQLiteBool true]
      map (_.datetime_value) actual `shouldEqual` [dt1, dt2, dt3]
      map (_.nullable_value) actual `shouldEqual` [Just "nested", Nothing, Just "value"]

    it "converts typed SET values and named DateTime and Json parameters before binding" \conn -> do
      SQLite.executeSimple (SQLite.SQL (createTableDDL @EventsTable)) conn # void
      let before = mkDateTime 2024 4 5 6 7 8
      let after = mkDateTime 2025 5 6 7 8 9
      let original = unsafeToForeign { version: 1, nested: { ok: false } }
      let replacement = unsafeToForeign { version: 2, nested: { ok: true } }
      runExecute conn {}
        (from eventsTable # insert { title: "before", metadata: Json original, created_at: before }) # void
      changed <- runExecute conn { created_at: before }
        ( from eventsTable
            # set { title: "after", metadata: Json replacement, created_at: after }
            # where_ @"created_at = $created_at"
        )
      changed `shouldEqual` 1
      rows <- runQuery conn { metadata: Json replacement, created_at: after }
        ( from eventsTable
            # select @"title, metadata, created_at"
            # where_ @"metadata = $metadata AND created_at = $created_at"
        )
      let actual = rows :: Array { title :: String, metadata :: Json, created_at :: DateTime }
      map (_.title) actual `shouldEqual` ["after"]
      map (_.created_at) actual `shouldEqual` [after]
      let Json stored = unsafePartial $ fromJust $ map (_.metadata) actual # Array.head
      unsafeStringify stored `shouldEqual` unsafeStringify replacement
      SQLite.executeSimple (SQLite.SQL (createTableDDL @DateTimeTable)) conn # void
      let sqlDate = unsafePartial do
            let year = fromJust (toEnum 2025)
            let month = fromJust (toEnum 5)
            let day = fromJust (toEnum 6)
            SQLDate (canonicalDate year month day)
      let sqlTime = unsafePartial do
            let hour = fromJust (toEnum 7)
            let minute = fromJust (toEnum 8)
            let second = fromJust (toEnum 9)
            let millisecond = fromJust (toEnum 0)
            SQLTime (Time hour minute second millisecond)
      runExecute conn {}
        (from (Proxy :: Proxy DateTimeTable) # insert { date_col: sqlDate, time_col: sqlTime, dt_col: after }) # void
      dateRows <- runQuery conn { date_col: sqlDate, time_col: sqlTime }
        ( from (Proxy :: Proxy DateTimeTable)
            # select @"date_col, time_col"
            # where_ @"date_col = $date_col AND time_col = $time_col"
        )
      let dateValues = dateRows :: Array { date_col :: SQLDate, time_col :: SQLTime }
      map (_.date_col) dateValues `shouldEqual` [sqlDate]
      map (_.time_col) dateValues `shouldEqual` [sqlTime]

    it "use one ToSQLiteValue instance for typed, named, and positional Maybe Json values" \conn -> do
      SQLite.executeSimple (SQLite.SQL (createTableDDL @NullableJsonTable)) conn # void
      let obj = unsafeToForeign { source: "nested", depth: 2 }
      runExecute conn {} (from nullableJsonTable # insert { metadata: Just (Json obj) }) # void
      SQLite.execute
        (SQLite.SQL "INSERT INTO nullable_json (metadata) VALUES (?1)")
        [ SQLite.toSQLiteValue (Just (Just (Json obj)) :: Maybe (Maybe Json)) ]
        conn # void
      matching <- runQuery conn { metadata: Just (Json obj) }
        (from nullableJsonTable # select @"metadata" # whereRaw @"metadata = $metadata" @(metadata :: Maybe Json) # orderBy @"id")
      let values = map (_.metadata) (matching :: Array { metadata :: Maybe Json })
      Array.length values `shouldEqual` 2
      let serialized = values <#> \value -> case value of
            Nothing -> ""
            Just (Json json) -> unsafeStringify json
      serialized `shouldEqual` [unsafeStringify obj, unsafeStringify obj]

    it "uses the typed named conversion invariant inside transactions" \_ -> do
      conn <- withTempDb
      SQLite.executeSimple (SQLite.SQL (createTableDDL @EventsTable)) conn # void
      let dt = mkDateTime 2026 6 7 8 9 10
      let obj = unsafeToForeign { transaction: true }
      runExecute conn {} (from eventsTable # insert { title: "tx", metadata: Json obj, created_at: dt }) # void
      txn <- SQLite.begin conn
      changed <- runExecuteTx txn { created_at: dt }
        (from eventsTable # set { title: "updated" } # where_ @"created_at = $created_at")
      changed `shouldEqual` 1
      rows <- runQueryTx txn { metadata: Json obj }
        (from eventsTable # select @"title" # where_ @"metadata = $metadata")
      map (_.title) (rows :: Array { title :: String }) `shouldEqual` ["updated"]
      one <- SQLite.txQueryOne
        (SQLite.SQL "SELECT title FROM events WHERE created_at = ?1")
        [SQLite.toSQLiteValue dt]
        txn
      isNothing one `shouldEqual` false
      SQLite.commit txn
      SQLite.close conn # liftEffect

    it "accepts signed 64-bit BigInt limits and rejects invalid driver values" \_ -> do
      conn <- liftEffect $ SQLite.sqlite { url: ":memory:", intMode: "bigint" }
      SQLite.executeSimple (SQLite.SQL (createTableDDL @BigIntBindingsTable)) conn # void
      let minInt64 = unsafePartial $ fromJust $ JS.BigInt.fromString "-9223372036854775808"
      let maxInt64 = unsafePartial $ fromJust $ JS.BigInt.fromString "9223372036854775807"
      let belowMin = unsafePartial $ fromJust $ JS.BigInt.fromString "-9223372036854775809"
      let aboveMax = unsafePartial $ fromJust $ JS.BigInt.fromString "9223372036854775808"
      SQLite.execute (SQLite.SQL "INSERT INTO bigint_bindings (value) VALUES (?1), (?2)")
        [SQLite.toSQLiteValue minInt64, SQLite.toSQLiteValue maxInt64] conn # void
      rows <- runQuery conn {} (from bigIntBindingsTable # select @"value" # orderBy @"id")
      map (_.value) (rows :: Array { value :: BigInt }) `shouldEqual` [minInt64, maxInt64]
      expectError $ SQLite.execute (SQLite.SQL "SELECT ?1") [SQLite.toSQLiteValue belowMin] conn
      expectError $ SQLite.execute (SQLite.SQL "SELECT ?1") [SQLite.toSQLiteValue aboveMax] conn
      expectError $ SQLite.execute (SQLite.SQL "SELECT ?1") [SQLite.toSQLiteValue Number.nan] conn
      expectError $ SQLite.execute (SQLite.SQL "SELECT ?1") [SQLite.toSQLiteValue Number.infinity] conn
      expectError $ SQLite.execute (SQLite.SQL "SELECT ?1") [SQLite.toSQLiteValue undefinedValue] conn
      expectError $ SQLite.execute (SQLite.SQL "SELECT ?1") [SQLite.toSQLiteValue (unsafeToForeign { invalid: true })] conn
      SQLite.close conn # liftEffect

  describe "How to bind application values" do
    it "bind Just through its inner ToSQLiteValue instance" \conn -> do
      SQLite.executeSimple (SQLite.SQL (createTableDDL @UsersTable)) conn # void
      SQLite.execute
        (SQLite.SQL "INSERT INTO users (name, email, age) VALUES (?1, ?2, ?3)")
        [ SQLite.toSQLiteValue "Alice"
        , SQLite.toSQLiteValue "a@b.com"
        , SQLite.toSQLiteValue (Just 42 :: Maybe Int)
        ]
        conn # void
      rows <- runQuery conn {} (from usersTable # selectAll)
      let ages = map (_.age) (rows :: Array { id :: Int, name :: String, email :: String, age :: Maybe Int })
      ages `shouldEqual` [Just 42]

    it "Maybe Json: Just → JSON; Nothing → SQL NULL" \conn -> do
      SQLite.executeSimple (SQLite.SQL (createTableDDL @NullableJsonTable)) conn # void
      let profile = Json $ unsafeToForeign { name: "Ada", roles: [ "admin" ] }
      runExecute conn {} (from nullableJsonTable # insert { metadata: Just profile }) # void
      runExecute conn {} (from nullableJsonTable # insert { metadata: Nothing }) # void

      rows <- runQuery conn {} (from nullableJsonTable # select @"metadata" # orderBy @"id")
      let metadata = rows <#> \row -> renderJson <$> row.metadata
      metadata `shouldEqual` [ Just (renderJson profile), Nothing ]

    it "bind Boolean as SQLite integers and decode it as SQLiteBool" \conn -> do
      SQLite.executeSimple (SQLite.SQL (createTableDDL @ConfigTable)) conn # void
      SQLite.execute (SQLite.SQL "INSERT INTO config (active) VALUES (?1)") [ SQLite.toSQLiteValue true ] conn # void
      SQLite.execute (SQLite.SQL "INSERT INTO config (active) VALUES (?1)") [ SQLite.toSQLiteValue false ] conn # void
      rows <- runQuery conn {} (from (Proxy :: Proxy ConfigTable) # selectAll # orderBy @"id")
      let actives = map (_.active) (rows :: Array { id :: Int, active :: SQLiteBool, role :: String, score :: Int })
      actives `shouldEqual` [SQLiteBool true, SQLiteBool false]

    it "batch with single statement" \conn -> do
      SQLite.executeSimple (SQLite.SQL (createTableDDL @UsersTable)) conn # void
      results <- SQLite.batch SQLite.Write
        [ { sql: "INSERT INTO users (name, email) VALUES (?1, ?2)", args: map SQLite.toSQLiteValue ["Solo", "s@t.com"] } ]
        conn
      Array.length results `shouldEqual` 1
      rows <- runQuery conn {} (from usersTable # selectAll)
      let names = map (_.name) (rows :: Array { id :: Int, name :: String, email :: String, age :: Maybe Int })
      names `shouldEqual` ["Solo"]

    it "batch with Deferred mode" \conn -> do
      SQLite.executeSimple (SQLite.SQL (createTableDDL @UsersTable)) conn # void
      results <- SQLite.batch SQLite.Deferred
        [ { sql: "INSERT INTO users (name, email) VALUES (?1, ?2)", args: map SQLite.toSQLiteValue ["A", "a@b.com"] }
        , { sql: "INSERT INTO users (name, email) VALUES (?1, ?2)", args: map SQLite.toSQLiteValue ["B", "b@c.com"] }
        ]
        conn
      Array.length results `shouldEqual` 2

    it "lastInsertRowid is populated as BigInt" \conn -> do
      SQLite.executeSimple (SQLite.SQL (createTableDDL @UsersTable)) conn # void
      result <- SQLite.query (SQLite.SQL "INSERT INTO users (name, email) VALUES (?1, ?2)") (map SQLite.toSQLiteValue ["Alice", "a@b.com"]) conn
      result.lastInsertRowid `shouldEqual` Just (JS.BigInt.fromInt 1)

    it "multiple inserts produce incrementing rowids" \conn -> do
      SQLite.executeSimple (SQLite.SQL (createTableDDL @UsersTable)) conn # void
      r1 <- SQLite.query (SQLite.SQL "INSERT INTO users (name, email) VALUES (?1, ?2)") (map SQLite.toSQLiteValue ["A", "a@b.com"]) conn
      r2 <- SQLite.query (SQLite.SQL "INSERT INTO users (name, email) VALUES (?1, ?2)") (map SQLite.toSQLiteValue ["B", "b@c.com"]) conn
      r1.lastInsertRowid `shouldEqual` Just (JS.BigInt.fromInt 1)
      r2.lastInsertRowid `shouldEqual` Just (JS.BigInt.fromInt 2)

  describe "How parameter binding protects SQL and preserves values" do
    it "single quotes in string values don't corrupt SQL" \conn -> do
      SQLite.executeSimple (SQLite.SQL (createTableDDL @UsersTable)) conn # void
      runExecute conn {} (from usersTable # insert { name: "O'Brien", email: "o@b.com" }) # void
      rows <- runQuery conn { name: "O'Brien" } (from usersTable # selectAll # where_ @"name = $name")
      let names = map (_.name) (rows :: Array { id :: Int, name :: String, email :: String, age :: Maybe Int })
      names `shouldEqual` ["O'Brien"]

    it "empty string values round-trip" \conn -> do
      SQLite.executeSimple (SQLite.SQL (createTableDDL @UsersTable)) conn # void
      runExecute conn {} (from usersTable # insert { name: "", email: "" }) # void
      rows <- runQuery conn {} (from usersTable # selectAll)
      let names = map (_.name) (rows :: Array { id :: Int, name :: String, email :: String, age :: Maybe Int })
      names `shouldEqual` [""]

    it "same named param used twice in WHERE" \conn -> do
      SQLite.executeSimple (SQLite.SQL (createTableDDL @UsersTable)) conn # void
      runExecute conn {} (from usersTable # insert { name: "Alice", email: "Alice" }) # void
      runExecute conn {} (from usersTable # insert { name: "Alice", email: "other" }) # void
      rows <- runQuery conn { val: "Alice" }
        (from usersTable # selectAll # whereRaw @"name = $val AND email = $val" @(val :: String))
      let names = map (_.name) (rows :: Array { id :: Int, name :: String, email :: String, age :: Maybe Int })
      names `shouldEqual` ["Alice"]

    it "rollback undoes batch in transaction" \_ -> do
      conn <- withTempDb
      SQLite.executeSimple (SQLite.SQL (createTableDDL @UsersTable)) conn # void
      txn <- SQLite.begin conn
      SQLite.txBatch
        [ { sql: "INSERT INTO users (name, email) VALUES (?1, ?2)", args: map SQLite.toSQLiteValue ["A", "a@b.com"] }
        , { sql: "INSERT INTO users (name, email) VALUES (?1, ?2)", args: map SQLite.toSQLiteValue ["B", "b@c.com"] }
        ]
        txn # void
      SQLite.rollback txn
      rows <- runQuery conn {} (from usersTable # selectAll)
      let names = map (_.name) (rows :: Array { id :: Int, name :: String, email :: String, age :: Maybe Int })
      names `shouldEqual` []
      SQLite.close conn # liftEffect

    it "batch fails atomically on constraint violation" \conn -> do
      SQLite.executeSimple (SQLite.SQL (createTableDDL @UsersTable)) conn # void
      runExecute conn {} (from usersTable # insert { name: "Alice", email: "a@b.com" }) # void
      expectError $ SQLite.batch SQLite.Write
        [ { sql: "INSERT INTO users (name, email) VALUES (?1, ?2)", args: map SQLite.toSQLiteValue ["Bob", "b@c.com"] }
        , { sql: "INSERT INTO users (name, email) VALUES (?1, ?2)", args: map SQLite.toSQLiteValue ["Dupe", "a@b.com"] }
        ]
        conn
      rows <- runQuery conn {} (from usersTable # selectAll)
      let names = map (_.name) (rows :: Array { id :: Int, name :: String, email :: String, age :: Maybe Int })
      names `shouldEqual` ["Alice"]

    it "executeMultiple with trailing semicolons" \conn -> do
      SQLite.executeMultiple (createTableDDL @UsersTable <> ";;;") conn
      runExecute conn {} (from usersTable # insert { name: "ok", email: "ok@ok.com" }) # void
      rows <- runQuery conn {} (from usersTable # selectAll)
      Array.length rows `shouldEqual` 1

    it "double commit throws" \_ -> do
      conn <- withTempDb
      SQLite.executeSimple (SQLite.SQL (createTableDDL @UsersTable)) conn # void
      txn <- SQLite.begin conn
      SQLite.commit txn
      expectError $ SQLite.commit txn
      SQLite.close conn # liftEffect

    it "commit then rollback throws" \_ -> do
      conn <- withTempDb
      SQLite.executeSimple (SQLite.SQL (createTableDDL @UsersTable)) conn # void
      txn <- SQLite.begin conn
      SQLite.commit txn
      expectError $ SQLite.rollback txn
      SQLite.close conn # liftEffect

    it "unicode and emoji in string values" \conn -> do
      SQLite.executeSimple (SQLite.SQL (createTableDDL @UsersTable)) conn # void
      let val = "日本語テスト 🎉"
      runExecute conn {} (from usersTable # insert { name: val, email: "e@e.com" }) # void
      rows <- runQuery conn {} (from usersTable # selectAll)
      let names = map (_.name) (rows :: Array { id :: Int, name :: String, email :: String, age :: Maybe Int })
      names `shouldEqual` [val]

    it "all nullable columns set to NULL" \conn -> do
      SQLite.executeSimple (SQLite.SQL (createTableDDL @UsersTable)) conn # void
      runExecute conn {} (from usersTable # insert { name: "Ghost", email: "g@g.com", age: Nothing :: Maybe Int }) # void
      rows <- runQuery conn {} (from usersTable # selectAll)
      let ages = map (_.age) (rows :: Array { id :: Int, name :: String, email :: String, age :: Maybe Int })
      ages `shouldEqual` [Nothing]

    it "negative integers round-trip" \conn -> do
      SQLite.executeSimple (SQLite.SQL (createTableDDL @UsersTable)) conn # void
      runExecute conn {} (from usersTable # insert { name: "Neg", email: "n@n.com", age: Just (-42) }) # void
      rows <- runQuery conn { age: -42 } (from usersTable # selectAll # where_ @"age = $age")
      let ages = map (_.age) (rows :: Array { id :: Int, name :: String, email :: String, age :: Maybe Int })
      ages `shouldEqual` [Just (-42)]

    it "insert with all-default columns uses DEFAULT VALUES" \conn -> do
      SQLite.executeSimple (SQLite.SQL (createTableDDL @ConfigTable)) conn # void
      runExecute conn {} (from (Proxy :: Proxy ConfigTable) # insert {}) # void
      rows <- runQuery conn {} (from (Proxy :: Proxy ConfigTable) # selectAll)
      let scores = map (_.score) (rows :: Array { id :: Int, active :: SQLiteBool, role :: String, score :: Int })
      scores `shouldEqual` [0]

    it "insert overriding default values" \conn -> do
      SQLite.executeSimple (SQLite.SQL (createTableDDL @ConfigTable)) conn # void
      runExecute conn {} (from (Proxy :: Proxy ConfigTable) # insert { score: 99, role: "admin" }) # void
      rows <- runQuery conn {} (from (Proxy :: Proxy ConfigTable) # selectAll)
      let row = rows :: Array { id :: Int, active :: SQLiteBool, role :: String, score :: Int }
      map (_.score) row `shouldEqual` [99]
      map (_.role) row `shouldEqual` ["admin"]

    it "query after connection close throws" \_ -> do
      conn <- withTempDb
      SQLite.close conn # liftEffect
      expectError $ SQLite.querySimple (SQLite.SQL "SELECT 1") conn

    it "concurrent reads on same connection" \conn -> do
      SQLite.executeSimple (SQLite.SQL (createTableDDL @UsersTable)) conn # void
      runExecute conn {} (from usersTable # insert { name: "Alice", email: "a@b.com" }) # void
      results <- parSequence
        [ runQuery conn {} (from usersTable # selectAll)
        , runQuery conn {} (from usersTable # selectAll)
        ]
      let lengths = map Array.length (results :: Array (Array { id :: Int, name :: String, email :: String, age :: Maybe Int }))
      lengths `shouldEqual` [1, 1]

  describe "Boundary-value behavior" do
    it "MAX_SAFE_INTEGER round-trips as Number" \conn -> do
      SQLite.executeSimple (SQLite.SQL "CREATE TABLE bigints (id INTEGER PRIMARY KEY, val INTEGER NOT NULL)") conn # void
      SQLite.execute (SQLite.SQL "INSERT INTO bigints (val) VALUES (?1)") [SQLite.toSQLiteValue 9007199254740991.0] conn # void
      result <- SQLite.query (SQLite.SQL "SELECT val FROM bigints") [] conn
      Array.length result.rows `shouldEqual` 1

    it "zero and negative zero as Number" \conn -> do
      SQLite.executeSimple (SQLite.SQL "CREATE TABLE nums (id INTEGER PRIMARY KEY, val REAL NOT NULL)") conn # void
      SQLite.execute (SQLite.SQL "INSERT INTO nums (val) VALUES (?1)") [SQLite.toSQLiteValue 0.0] conn # void
      SQLite.execute (SQLite.SQL "INSERT INTO nums (val) VALUES (?1)") [SQLite.toSQLiteValue (-0.0)] conn # void
      result <- SQLite.query (SQLite.SQL "SELECT val FROM nums") [] conn
      Array.length result.rows `shouldEqual` 2

    it "very long string round-trips" \conn -> do
      SQLite.executeSimple (SQLite.SQL (createTableDDL @UsersTable)) conn # void
      let longStr = Array.foldl (<>) "" (Array.replicate 10000 "abcdefghij")
      runExecute conn {} (from usersTable # insert { name: longStr, email: "l@l.com" }) # void
      rows <- runQuery conn {} (from usersTable # selectAll)
      let names = map (_.name) (rows :: Array { id :: Int, name :: String, email :: String, age :: Maybe Int })
      names `shouldEqual` [longStr]

    it "null byte in string" \conn -> do
      SQLite.executeSimple (SQLite.SQL (createTableDDL @UsersTable)) conn # void
      let nullStr = "before\x0000after"
      runExecute conn {} (from usersTable # insert { name: nullStr, email: "null@b.com" }) # void
      rows <- runQuery conn {} (from usersTable # selectAll)
      Array.length rows `shouldEqual` 1

    it "backslash and double quotes in strings" \conn -> do
      SQLite.executeSimple (SQLite.SQL (createTableDDL @UsersTable)) conn # void
      let val = "back\\slash \"quoted\" end"
      runExecute conn {} (from usersTable # insert { name: val, email: "q@q.com" }) # void
      rows <- runQuery conn {} (from usersTable # selectAll)
      let names = map (_.name) (rows :: Array { id :: Int, name :: String, email :: String, age :: Maybe Int })
      names `shouldEqual` [val]

    it "SQLiteBool reads non-0/1 integers as true" \conn -> do
      SQLite.executeSimple (SQLite.SQL (createTableDDL @ConfigTable)) conn # void
      SQLite.execute (SQLite.SQL "INSERT INTO config (active) VALUES (42)") [] conn # void
      rows <- runQuery conn {} (from (Proxy :: Proxy ConfigTable) # selectAll)
      let actives = map (_.active) (rows :: Array { id :: Int, active :: SQLiteBool, role :: String, score :: Int })
      actives `shouldEqual` [SQLiteBool true]

    it "SELECT from empty table returns empty array" \conn -> do
      SQLite.executeSimple (SQLite.SQL (createTableDDL @UsersTable)) conn # void
      rows <- runQuery conn {} (from usersTable # selectAll)
      (rows :: Array { id :: Int, name :: String, email :: String, age :: Maybe Int }) `shouldEqual` []

    it "UPDATE zero rows returns 0" \conn -> do
      SQLite.executeSimple (SQLite.SQL (createTableDDL @UsersTable)) conn # void
      n <- SQLite.execute (SQLite.SQL "UPDATE users SET name = 'x' WHERE id = 999") [] conn
      n `shouldEqual` 0

    it "DELETE zero rows returns 0" \conn -> do
      SQLite.executeSimple (SQLite.SQL (createTableDDL @UsersTable)) conn # void
      n <- SQLite.execute (SQLite.SQL "DELETE FROM users WHERE id = 999") [] conn
      n `shouldEqual` 0

    it "queryOne on empty result returns Nothing" \conn -> do
      SQLite.executeSimple (SQLite.SQL (createTableDDL @UsersTable)) conn # void
      row <- SQLite.queryOne (SQLite.SQL "SELECT * FROM users WHERE id = 999") [] conn
      isNothing row `shouldEqual` true

    it "multiple sequential transactions on same connection" \_ -> do
      conn <- withTempDb
      SQLite.executeSimple (SQLite.SQL (createTableDDL @UsersTable)) conn # void
      txn1 <- SQLite.begin conn
      SQLite.txExecute (SQLite.SQL "INSERT INTO users (name, email) VALUES (?1, ?2)") (map SQLite.toSQLiteValue ["A", "a@a.com"]) txn1 # void
      SQLite.commit txn1
      txn2 <- SQLite.begin conn
      SQLite.txExecute (SQLite.SQL "INSERT INTO users (name, email) VALUES (?1, ?2)") (map SQLite.toSQLiteValue ["B", "b@b.com"]) txn2 # void
      SQLite.commit txn2
      result <- SQLite.query (SQLite.SQL "SELECT COUNT(*) as cnt FROM users") [] conn
      Array.length result.rows `shouldEqual` 1
      SQLite.close conn # liftEffect

    it "re-using rolled-back transaction throws" \_ -> do
      conn <- withTempDb
      SQLite.executeSimple (SQLite.SQL (createTableDDL @UsersTable)) conn # void
      txn <- SQLite.begin conn
      SQLite.rollback txn
      expectError $ SQLite.txExecute (SQLite.SQL "INSERT INTO users (name, email) VALUES (?1, ?2)") (map SQLite.toSQLiteValue ["Ghost", "g@g.com"]) txn
      SQLite.close conn # liftEffect

    it "ping returns true for open connection" \conn -> do
      result <- SQLite.ping conn
      result `shouldEqual` true

    it "ping returns false after close" \_ -> do
      conn <- withTempDb
      SQLite.close conn # liftEffect
      result <- SQLite.ping conn
      result `shouldEqual` false

    it "SQLDate round-trip" \conn -> do
      SQLite.executeSimple (SQLite.SQL (createTableDDL @DateTimeTable)) conn # void
      let date = unsafePartial do
            let year = fromJust (toEnum 2024)
            let month = fromJust (toEnum 3)
            let day = fromJust (toEnum 15)
            SQLDate (canonicalDate year month day)
      let time = unsafePartial do
            let h = fromJust (toEnum 10)
            let mi = fromJust (toEnum 30)
            let s = fromJust (toEnum 45)
            let ms = fromJust (toEnum 0)
            SQLTime (Time h mi s ms)
      let dt = mkDateTime 2024 3 15 10 30 45
      runExecute conn {} (from (Proxy :: Proxy DateTimeTable) # insert { date_col: date, time_col: time, dt_col: dt }) # void
      rows <- runQuery conn {} (from (Proxy :: Proxy DateTimeTable) # select @"date_col, time_col")
      let row = rows :: Array { date_col :: SQLDate, time_col :: SQLTime }
      map (_.date_col) row `shouldEqual` [date]
      map (_.time_col) row `shouldEqual` [time]

    it "SQLUUID round-trip" \conn -> do
      SQLite.executeSimple (SQLite.SQL (createTableDDL @UuidTable)) conn # void
      uuid <- UUID.genUUID # liftEffect
      let sqluuid = SQLUUID uuid
      runExecute conn {} (from (Proxy :: Proxy UuidTable) # insert { uuid_col: sqluuid }) # void
      rows <- runQuery conn {} (from (Proxy :: Proxy UuidTable) # select @"uuid_col")
      let uuids = map (_.uuid_col) (rows :: Array { uuid_col :: SQLUUID })
      uuids `shouldEqual` [sqluuid]

    it "multiple UNIQUE violations in batch all fail atomically" \conn -> do
      SQLite.executeSimple (SQLite.SQL (createTableDDL @UsersTable)) conn # void
      runExecute conn {} (from usersTable # insert { name: "Alice", email: "a@a.com" }) # void
      expectError $ SQLite.batch SQLite.Write
        [ { sql: "INSERT INTO users (name, email) VALUES (?1, ?2)", args: map SQLite.toSQLiteValue ["Bob", "a@a.com"] }
        , { sql: "INSERT INTO users (name, email) VALUES (?1, ?2)", args: map SQLite.toSQLiteValue ["Carol", "a@a.com"] }
        ]
        conn
      rows <- runQuery conn {} (from usersTable # selectAll)
      Array.length (rows :: Array { id :: Int, name :: String, email :: String, age :: Maybe Int }) `shouldEqual` 1

    it "all nullable columns NULL then non-NULL" \conn -> do
      SQLite.executeSimple (SQLite.SQL (createTableDDL @NullableEverythingTable)) conn # void
      runExecute conn {} (from (Proxy :: Proxy NullableEverythingTable) # insert {}) # void
      runExecute conn {} (from (Proxy :: Proxy NullableEverythingTable) # insert
        { name: Just "hello", age: Just 25, score: Just 3.14, active: Just (SQLiteBool true) }) # void
      rows <- runQuery conn {} (from (Proxy :: Proxy NullableEverythingTable) # selectAll # orderBy @"id")
      let r = rows :: Array { id :: Int, name :: Maybe String, age :: Maybe Int, score :: Maybe Number, active :: Maybe SQLiteBool }
      map (_.name) r `shouldEqual` [Nothing, Just "hello"]
      map (_.active) r `shouldEqual` [Nothing, Just (SQLiteBool true)]

    it "executeMultiple with empty string is no-op" \conn -> do
      SQLite.executeMultiple "" conn

    it "executeMultiple with only comments" \conn -> do
      SQLite.executeMultiple "-- this is a comment\n-- another comment" conn

    it "BigInt toSQLiteValue round-trips" \_ -> do
      conn <- liftEffect $ SQLite.sqlite { url: ":memory:", intMode: "bigint" }
      SQLite.executeSimple (SQLite.SQL "CREATE TABLE bigint_test (id INTEGER PRIMARY KEY, val INTEGER NOT NULL)") conn # void
      let big = unsafePartial $ fromJust $ JS.BigInt.fromString "9007199254740993"
      SQLite.execute (SQLite.SQL "INSERT INTO bigint_test (val) VALUES (?1)") [SQLite.toSQLiteValue big] conn # void
      result <- SQLite.query (SQLite.SQL "SELECT val FROM bigint_test") [] conn
      Array.length result.rows `shouldEqual` 1
      SQLite.close conn # liftEffect

    it "insert then select with WHERE on multiple columns" \conn -> do
      SQLite.executeSimple (SQLite.SQL (createTableDDL @UsersTable)) conn # void
      runExecute conn {} (from usersTable # insert { name: "Alice", email: "a@a.com", age: Just 30 }) # void
      runExecute conn {} (from usersTable # insert { name: "Bob", email: "b@b.com", age: Just 30 }) # void
      runExecute conn {} (from usersTable # insert { name: "Alice", email: "a2@a.com", age: Just 25 }) # void
      rows <- runQuery conn { name: "Alice", age: 30 }
        (from usersTable # selectAll # where_ @"name = $name AND age = $age")
      let emails = map (_.email) (rows :: Array { id :: Int, name :: String, email :: String, age :: Maybe Int })
      emails `shouldEqual` ["a@a.com"]

    it "batch with 100 inserts" \conn -> do
      SQLite.executeSimple (SQLite.SQL (createTableDDL @UsersTable)) conn # void
      let stmts = Array.range 1 100 <#> \i ->
            { sql: "INSERT INTO users (name, email) VALUES (?1, ?2)"
            , args: map SQLite.toSQLiteValue ["user" <> show i, "u" <> show i <> "@test.com"]
            }
      results <- SQLite.batch SQLite.Write stmts conn
      Array.length results `shouldEqual` 100
      countResult <- SQLite.query (SQLite.SQL "SELECT COUNT(*) as cnt FROM users") [] conn
      Array.length countResult.rows `shouldEqual` 1

    it "insert DEFAULT VALUES with RETURNING" \conn -> do
      SQLite.executeSimple (SQLite.SQL (createTableDDL @ConfigTable)) conn # void
      result <- SQLite.query (SQLite.SQL "INSERT INTO config DEFAULT VALUES RETURNING *") [] conn
      Array.length result.rows `shouldEqual` 1
      Array.length result.columns `shouldSatisfy` (_ > 0)

    it "F32Vector zero vector round-trips" \conn -> do
      SQLite.executeSimple (SQLite.SQL (createTableDDL @DocumentsTable)) conn # void
      let zeroVec = f32Vector @"3" [0.0, 0.0, 0.0]
      runExecute conn {} (from documentsTable # insert { title: "zero", body: "none", embedding: zeroVec }) # void
      rows <- runQuery conn {} (from documentsTable # select @"title, embedding")
      let embs = map (\r -> unF32Vector r.embedding) (rows :: Array { title :: String, embedding :: F32Vector "3" })
      embs `shouldEqual` [[0.0, 0.0, 0.0]]

    it "F32Vector precision loss from Float64 to Float32" \conn -> do
      SQLite.executeSimple (SQLite.SQL (createTableDDL @DocumentsTable)) conn # void
      let preciseVec = f32Vector @"3" [1.0000001, 2.0000002, 3.0000003]
      runExecute conn {} (from documentsTable # insert { title: "precise", body: "none", embedding: preciseVec }) # void
      rows <- runQuery conn {} (from documentsTable # select @"title, embedding")
      let embs = map (\r -> unF32Vector r.embedding) (rows :: Array { title :: String, embedding :: F32Vector "3" })
      let roundTripped = unsafePartial $ fromJust $ Array.head embs
      roundTripped `shouldSatisfy` \v -> v /= [1.0000001, 2.0000002, 3.0000003]

    it "write transaction blocks second write transaction" \_ -> do
      conn <- withTempDb
      SQLite.executeSimple (SQLite.SQL (createTableDDL @UsersTable)) conn # void
      txn <- SQLite.beginWithMode SQLite.Write conn
      expectError $ SQLite.beginWithMode SQLite.Write conn
      SQLite.rollback txn
      SQLite.close conn # liftEffect

    it "read transaction allows concurrent read transaction" \_ -> do
      conn <- withTempDb
      SQLite.executeSimple (SQLite.SQL (createTableDDL @UsersTable)) conn # void
      txn1 <- SQLite.beginWithMode SQLite.Read conn
      txn2 <- SQLite.beginWithMode SQLite.Read conn
      _ <- SQLite.txQuery (SQLite.SQL "SELECT * FROM users") [] txn1
      _ <- SQLite.txQuery (SQLite.SQL "SELECT * FROM users") [] txn2
      SQLite.commit txn1
      SQLite.commit txn2
      SQLite.close conn # liftEffect

    it "DateTime round-trip preserves value" \conn -> do
      SQLite.executeSimple (SQLite.SQL (createTableDDL @EventsTable)) conn # void
      let dt = mkDateTime 2024 6 15 14 30 0
      runExecute conn {} (from eventsTable # insert { title: "test", metadata: Json (unsafeToForeign {}), created_at: dt }) # void
      rows <- runQuery conn {} (from eventsTable # select @"created_at")
      let dts = map (_.created_at) (rows :: Array { created_at :: DateTime })
      dts `shouldEqual` [dt]

    it "define ToSQLiteValue once for newtypes used as foreign keys" \conn -> do
      SQLite.executeSimple (SQLite.SQL (createTableDDL @CodesTable)) conn # void
      SQLite.executeSimple (SQLite.SQL (createTableDDL @LinkedCodesTable)) conn # void
      runExecute conn {} (from (Proxy :: Proxy CodesTable) # insert { code: Code "alpha" }) # void
      runExecute conn {} (from (Proxy :: Proxy LinkedCodesTable) # insert { code: Code "alpha" }) # void
      rows <- runQuery conn {} (from (Proxy :: Proxy LinkedCodesTable) # select @"code")
      let codes = map (_.code) (rows :: Array { code :: Code })
      codes `shouldEqual` [Code "alpha"]

    it "Json round-trip with nested object" \conn -> do
      SQLite.executeSimple (SQLite.SQL (createTableDDL @EventsTable)) conn # void
      let obj = unsafeToForeign { key: "value", nested: { a: 1 } }
      runExecute conn {} (from eventsTable # insert { title: "test", metadata: Json obj, created_at: mkDateTime 2024 1 1 0 0 0 }) # void
      rows <- runQuery conn {} (from eventsTable # select @"metadata")
      Array.length (rows :: Array { metadata :: Json }) `shouldEqual` 1
      let Json f = unsafePartial $ fromJust $ Array.head (map _.metadata rows)
      unsafeStringify f `shouldEqual` unsafeStringify obj

    it "onConflictDoNothing does not insert duplicate" \conn -> do
      SQLite.executeSimple (SQLite.SQL (createTableDDL @UsersTable)) conn # void
      runExecute conn {} (from usersTable # insert { name: "Alice", email: "a@a.com" }) # void
      runExecute conn {} (from usersTable # insert { name: "Alice2", email: "a@a.com" } # onConflictDoNothing @"email") # void
      rows <- runQuery conn {} (from usersTable # selectAll)
      let names = map (_.name) (rows :: Array { id :: Int, name :: String, email :: String, age :: Maybe Int })
      names `shouldEqual` ["Alice"]

    it "onConflictDoNothing returns 0 rowsAffected on conflict" \conn -> do
      SQLite.executeSimple (SQLite.SQL (createTableDDL @UsersTable)) conn # void
      runExecute conn {} (from usersTable # insert { name: "Alice", email: "a@a.com" }) # void
      n <- runExecute conn {} (from usersTable # insert { name: "Alice2", email: "a@a.com" } # onConflictDoNothing @"email")
      n `shouldEqual` 0

    it "UNION ALL keeps duplicates" \conn -> do
      SQLite.executeSimple (SQLite.SQL (createTableDDL @UsersTable)) conn # void
      runExecute conn {} (from usersTable # insert { name: "Alice", email: "a@a.com" }) # void
      let q = from usersTable # select @"name"
      rows <- runQuery conn {} (unionAll q q)
      let names = map (_.name) (rows :: Array { name :: String })
      names `shouldEqual` ["Alice", "Alice"]

    it "INTERSECT returns common rows" \conn -> do
      SQLite.executeSimple (SQLite.SQL (createTableDDL @UsersTable)) conn # void
      runExecute conn {} (from usersTable # insert { name: "Alice", email: "a@a.com" }) # void
      runExecute conn {} (from usersTable # insert { name: "Bob", email: "b@b.com" }) # void
      let q1 = from usersTable # select @"name"
      let q2 = from usersTable # select @"name" # where_ @"name = $name"
      rows <- runQuery conn { name: "Alice" } (intersect q1 q2)
      let names = map (_.name) (rows :: Array { name :: String })
      names `shouldEqual` ["Alice"]

    it "EXCEPT removes matching rows" \conn -> do
      SQLite.executeSimple (SQLite.SQL (createTableDDL @UsersTable)) conn # void
      runExecute conn {} (from usersTable # insert { name: "Alice", email: "a@a.com" }) # void
      runExecute conn {} (from usersTable # insert { name: "Bob", email: "b@b.com" }) # void
      let q1 = from usersTable # select @"name"
      let q2 = from usersTable # select @"name" # where_ @"name = $name"
      rows <- runQuery conn { name: "Alice" } (except_ q1 q2)
      let names = map (_.name) (rows :: Array { name :: String })
      names `shouldEqual` ["Bob"]

libsqlSpec :: Spec Unit
libsqlSpec = before withTempDb do
  describe "libsql vector" do
    it "vector insert and read round-trip" \conn -> do
      SQLite.executeSimple (SQLite.SQL "DROP TABLE IF EXISTS vdocs") conn # void
      SQLite.executeSimple (SQLite.SQL (createTableDDL @VDocsTable)) conn # void
      let v1 = f32Vector @"3" [1.0, 0.0, 0.0]
      let v2 = f32Vector @"3" [0.0, 1.0, 0.0]
      runExecute conn {} (from vDocsTable # insert { title: "doc1", emb: v1 }) # void
      runExecute conn {} (from vDocsTable # insert { title: "doc2", emb: v2 }) # void
      rows <- runQuery conn {} (from vDocsTable # selectAll # orderBy @"id")
      let titles = map (_.title) (rows :: Array { id :: Int, title :: String, emb :: F32Vector "3" })
      titles `shouldEqual` ["doc1", "doc2"]
      let vecs = map (\r -> unF32Vector r.emb) rows
      vecs `shouldEqual` [[1.0, 0.0, 0.0], [0.0, 1.0, 0.0]]

    it "vector_distance_cos" \conn -> do
      SQLite.executeSimple (SQLite.SQL "DROP TABLE IF EXISTS vdocs") conn # void
      SQLite.executeSimple (SQLite.SQL (createTableDDL @VDocsTable)) conn # void
      let v1 = f32Vector @"3" [1.0, 0.0, 0.0]
      let v2 = f32Vector @"3" [0.0, 1.0, 0.0]
      runExecute conn {} (from vDocsTable # insert { title: "doc1", emb: v1 }) # void
      runExecute conn {} (from vDocsTable # insert { title: "doc2", emb: v2 }) # void
      let probe = f32Vector @"3" [1.0, 0.0, 0.0]
      distRows <- runQuery conn { probe: probe }
        ( from vDocsTable
            # select @"title, vector_distance_cos(emb, $probe) AS dist"
            # where_ @"vector_distance_cos(emb, $probe) IS NOT NULL"
            # orderByRaw @"dist ASC"
        )
      let results = map (\r -> r.title /\ r.dist) (distRows :: Array { title :: String, dist :: Number })
      results `shouldEqual` [("doc1" /\ 0.0), ("doc2" /\ 1.0)]

    it "vector_top_k via fromRaw" \conn -> do
      SQLite.executeSimple (SQLite.SQL "DROP INDEX IF EXISTS topk_idx") conn # void
      SQLite.executeSimple (SQLite.SQL "DROP TABLE IF EXISTS topk_docs") conn # void
      SQLite.executeSimple (SQLite.SQL "CREATE TABLE topk_docs (id INTEGER PRIMARY KEY, title TEXT NOT NULL, emb F32_BLOB(3) NOT NULL)") conn # void
      SQLite.executeSimple (SQLite.SQL ("INSERT INTO topk_docs VALUES (1, 'north', " <> vector32 [1.0, 0.0, 0.0] <> ")")) conn # void
      SQLite.executeSimple (SQLite.SQL ("INSERT INTO topk_docs VALUES (2, 'east', " <> vector32 [0.0, 1.0, 0.0] <> ")")) conn # void
      SQLite.executeSimple (SQLite.SQL ("INSERT INTO topk_docs VALUES (3, 'northeast', " <> vector32 [0.7, 0.7, 0.0] <> ")")) conn # void
      SQLite.executeSimple (SQLite.SQL "CREATE INDEX topk_idx ON topk_docs (libsql_vector_idx(emb))") conn # void
      let probe = f32Vector @"3" [1.0, 0.0, 0.0]
      rows <- runQuery conn { probe: probe }
        ( fromRaw @"vector_top_k('topk_idx', $probe, 2) AS top JOIN topk_docs ON topk_docs.rowid = top.id"
            # selectRaw @"topk_docs.title" @(title :: String)
            # whereRaw @"1 = 1" @(probe :: F32Vector "3")
        )
      let titles = map (_.title) (rows :: Array { title :: String })
      titles `shouldEqual` ["north", "northeast"]

main :: Effect Unit
main = launchAff_ do
  runSpec [ consoleReporter ] do
    spec
    libsqlSpec
