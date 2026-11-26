-- | A small shop's inventory as a typed REST API, kept in Postgres. Every route says in its type
-- | what it reads and what it can answer, SKUs and quantities are checked once at the door, and
-- | every query is a yoga-sql-types query whose parameters come from a record. Each request runs
-- | on its own goroutine, and so does its query.
module Main where

import Prelude

import Data.Array as Array
import Data.Either (Either(..), either)
import Data.Maybe (Maybe(..), maybe)
import Data.Newtype (class Newtype, un)
import Data.String as String
import Data.String.CodeUnits (toCharArray)
import Effect (Effect)
import Effect.Class (liftEffect)
import Go.IO (IO, launchIO_)
import Go.IO.Console (log)
import Yoga.Go.HTTP.Om (Handler, Host(..), OmIO, Port(..), createServer, defaultServerOptions, handle, listen, registerAPIWith, reject, respond)
import Yoga.Go.HTTP.Om.Route (GET, JSON, POST, Response, Route)
import Yoga.HTTP.API.Path (class ParseParam, type (/), type (:), type (:?))
import Yoga.JSON (class ReadForeign, class WriteForeign)
import Yoga.Om (ask)
import Yoga.Postgres as PG
import Yoga.Postgres.IO as PGIO
import Yoga.Postgres.OmIO (throwParseErrors)
import Yoga.Postgres.TypedQueryOmIO (executeSql, executeSqlOne)
import Yoga.SQL.PostgresTypes (SQLQuery, arg, sql, (^))

type InventoryAPI = { addProduct :: AddProduct, getProduct :: GetProduct, lowStock :: LowStock, sell :: Sell }

type AddProduct = Route POST "products"
  { body :: JSON NewProduct }
  (created :: { body :: Product }, badRequest :: { body :: Problem }, conflict :: { body :: Problem })

type GetProduct = Route GET ("products" / "sku" : Sku)
  {}
  (ok :: { body :: Product }, notFound :: { body :: Problem })

type LowStock = Route GET ("products" :? { below :: Int })
  {}
  (ok :: { body :: Array Product })

type Sell = Route POST ("products" / "sku" : Sku / "sell")
  { body :: JSON { quantity :: Int } }
  (ok :: { body :: Product }, badRequest :: { body :: Problem }, notFound :: { body :: Problem }, conflict :: { body :: Problem })

main :: Effect Unit
main = launchIO_ do
  postgresConnection <- PGIO.postgres { connection: PG.ConnectionString "postgres://postgres:postgres@localhost:5435/inventory" }
  migrate postgresConnection
  server <- createServer defaultServerOptions # liftEffect
  registerAPIWith @InventoryAPI { postgresConnection } { addProduct, getProduct, lowStock, sell } server # liftEffect
  address <- listen { host: Host "127.0.0.1", port: Port 8070 } server
  log ("inventory on http://127.0.0.1:" <> show (un Port address.port))

addProduct :: Handler AddProduct (postgresConnection :: PG.Connection)
addProduct = handle do
  { body } <- ask
  product <- validProduct body # orBadRequest
  added <- executeSqlOne @_ @Product shelveNew product # throwParseErrors
  maybe (reject @"conflict" { error: un Sku product.sku <> " is already on the shelf" }) (respond @"created") added

getProduct :: Handler GetProduct (postgresConnection :: PG.Connection)
getProduct = handle do
  { path } <- ask
  found <- executeSqlOne @_ @Product productBySku { sku: path.sku } # throwParseErrors
  maybe (reject @"notFound" (unknown path.sku)) (respond @"ok") found

lowStock :: Handler LowStock (postgresConnection :: PG.Connection)
lowStock = handle do
  { query } <- ask
  products <- executeSql @_ @Product productsBelow { below: query.below } # throwParseErrors
  respond @"ok" products

sell :: Handler Sell (postgresConnection :: PG.Connection)
sell = handle do
  { path, body } <- ask
  quantity <- parseStock body.quantity # orBadRequest
  sold <- executeSqlOne @_ @Product takeFromShelf { sku: path.sku, quantity } # throwParseErrors
  left <- executeSqlOne @_ @Product productBySku { sku: path.sku } # throwParseErrors
  case sold, left of
    Just product, _ -> respond @"ok" product
    _, Just product -> reject @"conflict" { error: "only " <> show (un Stock product.stock) <> " left" }
    _, _ -> reject @"notFound" (unknown path.sku)

-- The shelf: a table, and the queries on it. Each change is one statement, so concurrent
-- requests never see half a sale.

migrate :: PG.Connection -> IO Unit
migrate conn = void $ PGIO.executeSimple (PG.SQL createProducts) conn
  where
  createProducts = "CREATE TABLE IF NOT EXISTS products (sku TEXT PRIMARY KEY, name TEXT NOT NULL, stock INTEGER NOT NULL CHECK (stock >= 0))"

shelveNew :: SQLQuery (sku :: Sku, name :: ProductName, stock :: Stock)
shelveNew = sql $ "INSERT INTO products (sku, name, stock) VALUES (" ^ arg @Sku @"sku" ^ ", " ^ arg @ProductName @"name" ^ ", " ^ arg @Stock @"stock" ^ ") ON CONFLICT (sku) DO NOTHING RETURNING sku, name, stock"

productBySku :: SQLQuery (sku :: Sku)
productBySku = sql $ "SELECT sku, name, stock FROM products WHERE sku = " ^ arg @Sku @"sku"

productsBelow :: SQLQuery (below :: Maybe Int)
productsBelow = sql $ "SELECT sku, name, stock FROM products WHERE stock < COALESCE(" ^ arg @(Maybe Int) @"below" ^ ", stock + 1) ORDER BY sku COLLATE \"C\""

takeFromShelf :: SQLQuery (quantity :: Stock, sku :: Sku)
takeFromShelf = sql $ "UPDATE products SET stock = stock - wanted.quantity FROM (SELECT " ^ arg @Stock @"quantity" ^ "::int AS quantity) AS wanted WHERE sku = " ^ arg @Sku @"sku" ^ " AND stock >= wanted.quantity RETURNING sku, name, stock"

-- The domain: values that made it past the door are valid.

newtype Sku = Sku String
newtype ProductName = ProductName String
newtype Stock = Stock Int

type Product = { sku :: Sku, name :: ProductName, stock :: Stock }
type NewProduct = { sku :: String, name :: String, stock :: Int }
type Problem = { error :: String }

validProduct :: NewProduct -> Either String Product
validProduct { sku, name, stock } = { sku: _, name: _, stock: _ } <$> parseSku sku <*> parseName name <*> parseStock stock

parseSku :: String -> Either String Sku
parseSku text =
  if looksLikeASku then Right (Sku text)
  else Left ("a SKU is 3 to 16 of A-Z, 0-9 and -, not " <> show text)
  where
  looksLikeASku = between 3 16 (String.length text) && Array.all skuCharacter (toCharArray text)
  skuCharacter character = between 'A' 'Z' character || between '0' '9' character || character == '-'

parseName :: String -> Either String ProductName
parseName text
  | String.trim text == "" = Left "a product needs a name"
  | otherwise = Right (ProductName (String.trim text))

parseStock :: Int -> Either String Stock
parseStock count
  | count < 0 = Left ("a quantity can't be negative, got " <> show count)
  | otherwise = Right (Stock count)

-- Small helpers.

orBadRequest :: forall ctx err a. Either String a -> OmIO ctx (badRequest :: Response () Problem | err) a
orBadRequest = either (\error -> reject @"badRequest" { error }) pure

unknown :: Sku -> Problem
unknown sku = { error: "no product " <> un Sku sku }

derive instance Newtype Sku _
derive instance Newtype ProductName _
derive instance Newtype Stock _
derive newtype instance ReadForeign Sku
derive newtype instance ReadForeign ProductName
derive newtype instance ReadForeign Stock
derive newtype instance WriteForeign Sku
derive newtype instance WriteForeign ProductName
derive newtype instance WriteForeign Stock

instance ParseParam Sku where
  parseParam = parseSku
