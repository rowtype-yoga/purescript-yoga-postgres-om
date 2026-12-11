# Inventory API on Postgres

yoga-http-mog's [inventory API](https://github.com/rowtype-yoga/purescript-yoga-http-mog/tree/main/examples/inventory-api),
with the stock in Postgres instead of an `IORef`. Same routes, same answers, and it remembers
them when you restart it. One PureScript file, one Go binary.

- Four routes, each a type that says what it reads and what it can answer: a path capture, a query
  parameter, JSON bodies, and 200, 201, 400, 404 and 409 as the variants of its response row.
- SKUs, names and quantities become newtypes the moment they arrive, and they go into the
  queries as they are: a yoga-sql-types query says which ones it takes.
- On startup it creates the `products` table if there isn't one.
- Each change is one statement, so two requests selling the last widget can't both get it.

```purescript
type Sell = Route POST ("products" / "sku" : Sku / "sell")
  { body :: JSON { quantity :: Int } }
  (ok :: { body :: Product }, badRequest :: { body :: Problem }, notFound :: { body :: Problem }, conflict :: { body :: Problem })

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

takeFromShelf :: SQLQuery (quantity :: Stock, sku :: Sku)
takeFromShelf = sql $ "UPDATE products SET stock = stock - wanted.quantity FROM (SELECT " ^ arg @Stock @"quantity" ^ "::int AS quantity) AS wanted WHERE sku = " ^ arg @Sku @"sku" ^ " AND stock >= wanted.quantity RETURNING sku, name, stock"
```

The whole thing is [src/Main.purs](src/Main.purs).

## Running it

You need googoo 0.1.19-go.6 or newer, Go 1.27 and Docker.

```bash
cd examples/inventory-api
docker compose up -d --wait   # Postgres on port 5435
googoo run --go
```

It gets its packages from the
[Go package set](https://github.com/rowtype-yoga/purescript-go-package-sets), at the commit that moved yoga-postgres-omio to Mog.

```
$ curl --json '{"sku":"WIDGET-1","name":"Widget","stock":12}' localhost:8070/products
{"stock":12,"sku":"WIDGET-1","name":"Widget"}                                         201
$ curl --json '{"sku":"WIDGET-1","name":"Widget again","stock":1}' localhost:8070/products
{"error":"WIDGET-1 is already on the shelf"}                                          409
$ curl --json '{"sku":"widget","name":"Widget","stock":1}' localhost:8070/products
{"error":"a SKU is 3 to 16 of A-Z, 0-9 and -, not \"widget\""}                        400
$ curl --json '{"sku":"GADGET-2","name":"  Gadget ","stock":3}' localhost:8070/products
{"stock":3,"sku":"GADGET-2","name":"Gadget"}                                          201
$ curl localhost:8070/products/NOPE-9
{"error":"no product NOPE-9"}                                                         404
$ curl localhost:8070/products/no
{"error":"Invalid request","details":[{"field":"path","error":"Invalid path parameter 'sku': a SKU is 3 to 16 of A-Z, 0-9 and -, not \"no\""}]}   400
$ curl 'localhost:8070/products?below=5'
[{"stock":3,"sku":"GADGET-2","name":"Gadget"}]                                        200
$ curl --json '{"quantity":5}' localhost:8070/products/WIDGET-1/sell
{"stock":7,"sku":"WIDGET-1","name":"Widget"}                                          200
$ curl --json '{"quantity":50}' localhost:8070/products/WIDGET-1/sell
{"error":"only 7 left"}                                                               409
$ curl --json '{"quantity":-2}' localhost:8070/products/WIDGET-1/sell
{"error":"a quantity can't be negative, got -2"}                                      400
```

(The status codes on the right are from `curl -w`.) Stop it, start it again, and
`curl localhost:8070/products/WIDGET-1` still has 7 widgets. To start over,
`docker compose down -v`.
