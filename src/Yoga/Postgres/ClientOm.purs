module Yoga.Postgres.ClientOm where

import Prelude

import Data.Array (filter, intercalate, length, mapWithIndex, take)
import Data.Tuple.Nested (type (/\), (/\))
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Data.Nullable as Nullable
import Record (get) as Record
import Data.Symbol (class IsSymbol, reflectSymbol)
import Data.Traversable (traverse)
import Control.Monad.Error.Class (throwError, try)
import Effect.Aff.Class (liftAff)
import Effect.Exception (Error, error)
import Foreign (Foreign, MultipleErrors, unsafeFromForeign, unsafeToForeign)
import Foreign.Object.Unsafe (unsafeIndex) as Object
import Prim.Boolean (True, False)
import Prim.Row (class Cons, class Lacks, class Union) as Row
import Prim.RowList as RL
import Prim.Symbol (class Cons) as Symbol
import Prim.RowList (class RowToList)
import Prim.TypeError (class Fail, Text)
import Type.Proxy (Proxy(..))
import Type.RowList (class ListToRow)
import Yoga.JSON (class ReadForeign)
import Yoga.JSON as JSON
import Yoga.Om as Om
import Yoga.Postgres as PG
import Yoga.Postgres.Schema
  ( class ColumnCountRL, class ColumnNamesRL, class ExtractType
  , class FieldToPGValue, class InsertableColumnsRL, class RecordValuesRL
  , class RequiredColumnsRL, class SetClauseRL, class StripColumnsRL
  , class ValidateSetColumnsRL
  , Table, PrimaryKey, AutoIncrement, Unique, Default
  , ForeignKey, References, Nullable
  , columnCountRL, columnNamesRL, fieldToPGValue, recordValuesRL, setClauseRL
  , class ExtractWord, class SkipSpaces
  )
import Yoga.Postgres.Schema as Schema



-- | A column of a row whose type the statement fixes, as it is, unchecked.
unsafeColumn :: forall @name a. IsSymbol name => Foreign -> a
unsafeColumn row = unsafeFromForeign (Object.unsafeIndex (unsafeFromForeign row) (reflectSymbol (Proxy :: Proxy name)))

foreign import transactionErrorImpl :: Foreign -> Error
foreign import transactionFailureImpl :: Error -> Nullable.Nullable Foreign

transactionally
  :: forall r err a
   . Om.Om { postgresConnection :: PG.Connection | r } err a
  -> Om.Om { postgresConnection :: PG.Connection | r } err a
transactionally action = do
  context@{ postgresConnection } <- Om.ask
  Om.throwWhen
    { exception: error "Yoga.Postgres does not support nested transactions" }
    (PG.isTransactionConnection postgresConnection)
  outcome <- liftAff $ try $ PG.withTransaction
    (\transaction -> do
      let transactionContext = context { postgresConnection = PG.txToConnection transaction }
      Om.runReader transactionContext action >>= case _ of
        Left failure -> throwError (transactionErrorImpl (unsafeToForeign failure))
        Right value -> pure value
    )
    postgresConnection
  case outcome of
    Right value -> pure value
    Left cause -> case Nullable.toMaybe (transactionFailureImpl cause) of
      Just failure -> throwError (unsafeFromForeign failure)
      Nothing -> Om.throw { exception: cause }

-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
-- Query builder bridge (Schema.Q -> Om)
-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

run
  :: forall tables result params paramsRL stage r err
   . RowToList params paramsRL
  => Schema.ParamsToArray paramsRL params
  => ReadForeign { | result }
  => { | params }
  -> Schema.Q tables result params stage
  -> Om.Om { postgresConnection :: PG.Connection | r } (parseError :: MultipleErrors | err) (Array { | result })
run params q = do
  { postgresConnection } <- Om.ask
  Schema.runQuery postgresConnection params q # liftAff

runOne
  :: forall tables result params paramsRL stage r err
   . RowToList params paramsRL
  => Schema.ParamsToArray paramsRL params
  => ReadForeign { | result }
  => { | params }
  -> Schema.Q tables result params stage
  -> Om.Om { postgresConnection :: PG.Connection | r } (parseError :: MultipleErrors | err) (Maybe { | result })
runOne params q = do
  { postgresConnection } <- Om.ask
  Schema.runQueryOne postgresConnection params q # liftAff

exec
  :: forall tables params paramsRL stage r err
   . RowToList params paramsRL
  => Schema.ParamsToArray paramsRL params
  => { | params }
  -> Schema.Q tables () params stage
  -> Om.Om { postgresConnection :: PG.Connection | r } err Unit
exec params q = void (execCount params q)

execCount
  :: forall tables params paramsRL stage r err
   . RowToList params paramsRL
  => Schema.ParamsToArray paramsRL params
  => { | params }
  -> Schema.Q tables () params stage
  -> Om.Om { postgresConnection :: PG.Connection | r } err Int
execCount params q = do
  { postgresConnection } <- Om.ask
  Schema.runExecute postgresConnection params q # liftAff


-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
-- WHERE operators
-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

data Gt a = Gt a
data Gte a = Gte a
data Lt a = Lt a
data Lte a = Lte a
data Ne a = Ne a
data Like a = Like a
data ILike a = ILike a
data InArray a = InArray (Array a)
data IsNull = IsNull
data IsNotNull = IsNotNull
data Eq a = Eq a
data Or a b = Or a b
data Not a = Not a

gt :: forall a. a -> Gt a
gt = Gt

gte :: forall a. a -> Gte a
gte = Gte

lt :: forall a. a -> Lt a
lt = Lt

lte :: forall a. a -> Lte a
lte = Lte

ne :: forall a. a -> Ne a
ne = Ne

like_ :: forall a. a -> Like a
like_ = Like

ilike :: forall a. a -> ILike a
ilike = ILike

inArray :: forall a. Array a -> InArray a
inArray = InArray

isNull :: IsNull
isNull = IsNull

isNotNull :: IsNotNull
isNotNull = IsNotNull

eq_ :: forall a. a -> Eq a
eq_ = Eq

or_ :: forall a b. a -> b -> Or a b
or_ = Or

not_ :: forall a. a -> Not a
not_ = Not

-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
-- Extract the base type from an operator wrapper
-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

class ExtractWhereType :: Type -> Type -> Constraint
class ExtractWhereType wrapped baseType | wrapped -> baseType

instance ExtractWhereType (Gt a) a
else instance ExtractWhereType (Gte a) a
else instance ExtractWhereType (Lt a) a
else instance ExtractWhereType (Lte a) a
else instance ExtractWhereType (Ne a) a
else instance ExtractWhereType (Like a) a
else instance ExtractWhereType (ILike a) a
else instance ExtractWhereType (InArray a) a
else instance ExtractWhereType (Eq a) a
else instance ExtractWhereType a b => ExtractWhereType (Not a) b
else instance ExtractWhereType IsNull (Maybe a)
else instance ExtractWhereType IsNotNull (Maybe a)
else instance ExtractWhereType a c => ExtractWhereType (Or a b) c
else instance ExtractWhereType a a

-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
-- WHERE field SQL generation
-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

class WhereFieldSQL :: Type -> Constraint
class WhereFieldSQL a where
  whereFieldSQLFragment :: a -> String -> Int -> { sql :: String, values :: Array PG.PGValue, nextIdx :: Int }

instance FieldToPGValue a => WhereFieldSQL (Gt a) where
  whereFieldSQLFragment (Gt a) col idx =
    { sql: col <> " > $" <> show idx, values: [ fieldToPGValue a ], nextIdx: idx + 1 }

else instance FieldToPGValue a => WhereFieldSQL (Gte a) where
  whereFieldSQLFragment (Gte a) col idx =
    { sql: col <> " >= $" <> show idx, values: [ fieldToPGValue a ], nextIdx: idx + 1 }

else instance FieldToPGValue a => WhereFieldSQL (Lt a) where
  whereFieldSQLFragment (Lt a) col idx =
    { sql: col <> " < $" <> show idx, values: [ fieldToPGValue a ], nextIdx: idx + 1 }

else instance FieldToPGValue a => WhereFieldSQL (Lte a) where
  whereFieldSQLFragment (Lte a) col idx =
    { sql: col <> " <= $" <> show idx, values: [ fieldToPGValue a ], nextIdx: idx + 1 }

else instance FieldToPGValue a => WhereFieldSQL (Ne a) where
  whereFieldSQLFragment (Ne a) col idx =
    { sql: col <> " != $" <> show idx, values: [ fieldToPGValue a ], nextIdx: idx + 1 }

else instance FieldToPGValue a => WhereFieldSQL (Like a) where
  whereFieldSQLFragment (Like a) col idx =
    { sql: col <> " LIKE $" <> show idx, values: [ fieldToPGValue a ], nextIdx: idx + 1 }

else instance FieldToPGValue a => WhereFieldSQL (ILike a) where
  whereFieldSQLFragment (ILike a) col idx =
    { sql: col <> " ILIKE $" <> show idx, values: [ fieldToPGValue a ], nextIdx: idx + 1 }

else instance FieldToPGValue a => WhereFieldSQL (InArray a) where
  whereFieldSQLFragment (InArray arr) col idx =
    { sql: col <> " = ANY($" <> show idx <> ")", values: [ PG.unsafePGValue arr ], nextIdx: idx + 1 }

else instance WhereFieldSQL IsNull where
  whereFieldSQLFragment _ col idx =
    { sql: col <> " IS NULL", values: [], nextIdx: idx }

else instance WhereFieldSQL IsNotNull where
  whereFieldSQLFragment _ col idx =
    { sql: col <> " IS NOT NULL", values: [], nextIdx: idx }

else instance FieldToPGValue a => WhereFieldSQL (Eq a) where
  whereFieldSQLFragment (Eq a) col idx =
    { sql: col <> " = $" <> show idx, values: [ fieldToPGValue a ], nextIdx: idx + 1 }

else instance (WhereFieldSQL a, WhereFieldSQL b) => WhereFieldSQL (Or a b) where
  whereFieldSQLFragment (Or a b) col idx = do
    let ra = whereFieldSQLFragment a col idx
    let rb = whereFieldSQLFragment b col ra.nextIdx
    { sql: "(" <> ra.sql <> " OR " <> rb.sql <> ")", values: ra.values <> rb.values, nextIdx: rb.nextIdx }

else instance (WhereFieldSQL a) => WhereFieldSQL (Not a) where
  whereFieldSQLFragment (Not a) col idx = do
    let r = whereFieldSQLFragment a col idx
    { sql: "NOT (" <> r.sql <> ")", values: r.values, nextIdx: r.nextIdx }

else instance FieldToPGValue a => WhereFieldSQL a where
  whereFieldSQLFragment a col idx =
    { sql: col <> " = $" <> show idx, values: [ fieldToPGValue a ], nextIdx: idx + 1 }

-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
-- Validate WHERE columns against table (supports operators)
-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

class ValidateWhereColumnsRL :: RL.RowList Type -> Row Type -> Constraint
class ValidateWhereColumnsRL rl cols

instance ValidateWhereColumnsRL RL.Nil cols
instance
  ( Row.Cons name entry rest cols
  , ExtractType entry colType
  , ExtractWhereType whereType baseType
  , ValidateWhereColumnsRL tail cols
  ) =>
  ValidateWhereColumnsRL (RL.Cons name whereType tail) cols

-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
-- WHERE clause RowList traversal
-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

class WhereClauseRL :: RL.RowList Type -> Row Type -> Constraint
class WhereClauseRL rl row where
  whereClauseFragments :: Proxy rl -> { | row } -> Int -> { sql :: Array String, values :: Array PG.PGValue, nextIdx :: Int }

instance WhereClauseRL RL.Nil row where
  whereClauseFragments _ _ idx = { sql: [], values: [], nextIdx: idx }

instance
  ( IsSymbol name
  , Row.Cons name typ rest row
  , WhereFieldSQL typ
  , WhereClauseRL tail row
  ) =>
  WhereClauseRL (RL.Cons name typ tail) row where
  whereClauseFragments _ rec idx = do
    let value = Record.get (Proxy :: Proxy name) rec
    let col = reflectSymbol (Proxy :: Proxy name)
    let field = whereFieldSQLFragment value col idx
    let rest = whereClauseFragments (Proxy :: Proxy tail) rec field.nextIdx
    { sql: [ field.sql ] <> rest.sql, values: field.values <> rest.values, nextIdx: rest.nextIdx }

-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
-- Type extraction from tables
-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

class TableRow :: Type -> Row Type -> Constraint
class TableRow table row | table -> row

instance
  ( RowToList cols rl
  , StripColumnsRL rl outRL
  , ListToRow outRL row
  ) =>
  TableRow (Table name cols) row

class InsertableRow :: Type -> Row Type -> Constraint
class InsertableRow table row | table -> row

instance
  ( RowToList cols rl
  , InsertableColumnsRL rl insertRL
  , ListToRow insertRL row
  ) =>
  InsertableRow (Table name cols) row

-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
-- Primary key extraction
-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

class HasPrimaryKeyConstraint :: Type -> Boolean -> Constraint
class HasPrimaryKeyConstraint a result | a -> result

instance HasPrimaryKeyConstraint (PrimaryKey a) True
else instance HasPrimaryKeyConstraint a result => HasPrimaryKeyConstraint (AutoIncrement a) result
else instance HasPrimaryKeyConstraint a result => HasPrimaryKeyConstraint (Unique a) result
else instance HasPrimaryKeyConstraint a result => HasPrimaryKeyConstraint (Default s a) result
else instance HasPrimaryKeyConstraint a result => HasPrimaryKeyConstraint (ForeignKey t r c a) result
else instance HasPrimaryKeyConstraint a result => HasPrimaryKeyConstraint (Nullable a) result
else instance HasPrimaryKeyConstraint a False

class FindPrimaryKeyRL :: RL.RowList Type -> Symbol -> Type -> Constraint
class FindPrimaryKeyRL rl colName colType | rl -> colName colType

instance Fail (Text "Table has no primary key column") => FindPrimaryKeyRL RL.Nil "" Unit

instance
  ( HasPrimaryKeyConstraint entry isPK
  , FindPrimaryKeyDecide isPK name entry tail colName colType
  ) =>
  FindPrimaryKeyRL (RL.Cons name entry tail) colName colType

class FindPrimaryKeyDecide :: Boolean -> Symbol -> Type -> RL.RowList Type -> Symbol -> Type -> Constraint
class FindPrimaryKeyDecide isPK name entry tail colName colType | isPK name entry tail -> colName colType

instance ExtractType entry colType => FindPrimaryKeyDecide True name entry tail name colType
instance FindPrimaryKeyRL tail colName colType => FindPrimaryKeyDecide False name entry tail colName colType

class FindPrimaryKey :: Type -> Symbol -> Type -> Constraint
class FindPrimaryKey table colName colType | table -> colName colType

instance
  ( RowToList cols rl
  , FindPrimaryKeyRL rl colName colType
  ) =>
  FindPrimaryKey (Table name cols) colName colType

-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
-- Foreign key detection for auto-joins
-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

class HasForeignKeyTo :: Type -> Symbol -> Boolean -> Constraint
class HasForeignKeyTo colType tableName result | colType tableName -> result

instance HasForeignKeyTo (ForeignKey table References col a) table True
else instance HasForeignKeyTo a tn result => HasForeignKeyTo (PrimaryKey a) tn result
else instance HasForeignKeyTo a tn result => HasForeignKeyTo (AutoIncrement a) tn result
else instance HasForeignKeyTo a tn result => HasForeignKeyTo (Unique a) tn result
else instance HasForeignKeyTo a tn result => HasForeignKeyTo (Default s a) tn result
else instance HasForeignKeyTo a tn result => HasForeignKeyTo (Nullable a) tn result
else instance HasForeignKeyTo a tn False

class ExtractForeignKeyCol :: Type -> Symbol -> Symbol -> Constraint
class ExtractForeignKeyCol colType tableName refCol | colType tableName -> refCol

instance ExtractForeignKeyCol (ForeignKey table References col a) table col
else instance ExtractForeignKeyCol a tn col => ExtractForeignKeyCol (PrimaryKey a) tn col
else instance ExtractForeignKeyCol a tn col => ExtractForeignKeyCol (AutoIncrement a) tn col
else instance ExtractForeignKeyCol a tn col => ExtractForeignKeyCol (Unique a) tn col
else instance ExtractForeignKeyCol a tn col => ExtractForeignKeyCol (Default s a) tn col
else instance ExtractForeignKeyCol a tn col => ExtractForeignKeyCol (Nullable a) tn col

class FindForeignKeyToRL :: RL.RowList Type -> Symbol -> Symbol -> Symbol -> Constraint
class FindForeignKeyToRL childRL parentName localCol parentCol | childRL parentName -> localCol parentCol

instance
  Fail (Text "No foreign key found referencing the target table")
  => FindForeignKeyToRL RL.Nil parentName "" ""

instance
  ( HasForeignKeyTo entry parentName hasFK
  , FindForeignKeyToDecide hasFK name entry tail parentName localCol parentCol
  ) =>
  FindForeignKeyToRL (RL.Cons name entry tail) parentName localCol parentCol

class FindForeignKeyToDecide :: Boolean -> Symbol -> Type -> RL.RowList Type -> Symbol -> Symbol -> Symbol -> Constraint
class FindForeignKeyToDecide hasFK name entry tail parentName localCol parentCol
  | hasFK name entry tail parentName -> localCol parentCol

instance
  ExtractForeignKeyCol entry parentName parentCol
  => FindForeignKeyToDecide True name entry tail parentName name parentCol

instance
  FindForeignKeyToRL tail parentName localCol parentCol
  => FindForeignKeyToDecide False name entry tail parentName localCol parentCol

class FindForeignKeyTo :: Type -> Symbol -> Symbol -> Symbol -> Constraint
class FindForeignKeyTo childTable parentTableName localCol parentCol
  | childTable parentTableName -> localCol parentCol

instance
  ( RowToList cols rl
  , FindForeignKeyToRL rl parentName localCol parentCol
  ) =>
  FindForeignKeyTo (Table name cols) parentName localCol parentCol


-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
-- Partial select (pick columns)
-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

class ParseColumnList :: Symbol -> Row Type -> RL.RowList Type -> Constraint
class ParseColumnList sym cols resultRL | sym cols -> resultRL

instance ParseColumnList "" cols RL.Nil
else instance
  ( ExtractWord sym word rest
  , IsSymbol word
  , Row.Cons word entry restCols cols
  , ExtractType entry colType
  , ParseColumnListContinue rest cols tailRL
  ) =>
  ParseColumnList sym cols (RL.Cons word colType tailRL)

class ParseColumnListContinue :: Symbol -> Row Type -> RL.RowList Type -> Constraint
class ParseColumnListContinue rest cols resultRL | rest cols -> resultRL

instance ParseColumnListContinue "" cols RL.Nil
else instance
  ( Symbol.Cons "," tail rest
  , SkipSpaces tail rest'
  , ParseColumnList rest' cols resultRL
  ) =>
  ParseColumnListContinue rest cols resultRL


selectFrom
  :: forall @colsStr name cols resultRL result r err
   . IsSymbol name
  => IsSymbol colsStr
  => ParseColumnList colsStr cols resultRL
  => ColumnNamesRL resultRL
  => ListToRow resultRL result
  => ReadForeign { | result }
  => Proxy (Table name cols)
  -> Om.Om { postgresConnection :: PG.Connection | r } (parseError :: MultipleErrors | err) (Array { | result })
selectFrom _ = do
  { postgresConnection } <- Om.ask
  result <- PG.query (PG.SQL sql) [] postgresConnection # liftAff
  traverse parseRow result.rows
  where
  colNames = columnNamesRL (Proxy :: Proxy resultRL)
  sql = "SELECT " <> intercalate ", " colNames
    <> " FROM " <> reflectSymbol (Proxy :: Proxy name)

selectOneFrom
  :: forall @colsStr name cols resultRL result r err
   . IsSymbol name
  => IsSymbol colsStr
  => ParseColumnList colsStr cols resultRL
  => ColumnNamesRL resultRL
  => ListToRow resultRL result
  => ReadForeign { | result }
  => Proxy (Table name cols)
  -> Om.Om { postgresConnection :: PG.Connection | r } (parseError :: MultipleErrors | err) (Maybe { | result })
selectOneFrom _ = do
  { postgresConnection } <- Om.ask
  maybeRow <- PG.queryOne (PG.SQL sql) [] postgresConnection # liftAff
  traverse parseRow maybeRow
  where
  colNames = columnNamesRL (Proxy :: Proxy resultRL)
  sql = "SELECT " <> intercalate ", " colNames
    <> " FROM " <> reflectSymbol (Proxy :: Proxy name)

selectFromWhere
  :: forall @colsStr name cols resultRL result whereRow whereRL r err
   . IsSymbol name
  => IsSymbol colsStr
  => ParseColumnList colsStr cols resultRL
  => ColumnNamesRL resultRL
  => ListToRow resultRL result
  => RowToList whereRow whereRL
  => ValidateWhereColumnsRL whereRL cols
  => WhereClauseRL whereRL whereRow
  => ReadForeign { | result }
  => { | whereRow }
  -> Proxy (Table name cols)
  -> Om.Om { postgresConnection :: PG.Connection | r } (parseError :: MultipleErrors | err) (Array { | result })
selectFromWhere whereRec _ = do
  { postgresConnection } <- Om.ask
  result <- PG.query (PG.SQL sql) values postgresConnection # liftAff
  traverse parseRow result.rows
  where
  colNames = columnNamesRL (Proxy :: Proxy resultRL)
  whereResult = whereClauseFragments (Proxy :: Proxy whereRL) whereRec 1
  sql = "SELECT " <> intercalate ", " colNames
    <> " FROM " <> reflectSymbol (Proxy :: Proxy name)
    <> " WHERE " <> intercalate " AND " whereResult.sql
  values = whereResult.values

selectOneFromWhere
  :: forall @colsStr name cols resultRL result whereRow whereRL r err
   . IsSymbol name
  => IsSymbol colsStr
  => ParseColumnList colsStr cols resultRL
  => ColumnNamesRL resultRL
  => ListToRow resultRL result
  => RowToList whereRow whereRL
  => ValidateWhereColumnsRL whereRL cols
  => WhereClauseRL whereRL whereRow
  => ReadForeign { | result }
  => { | whereRow }
  -> Proxy (Table name cols)
  -> Om.Om { postgresConnection :: PG.Connection | r } (parseError :: MultipleErrors | err) (Maybe { | result })
selectOneFromWhere whereRec _ = do
  { postgresConnection } <- Om.ask
  maybeRow <- PG.queryOne (PG.SQL sql) values postgresConnection # liftAff
  traverse parseRow maybeRow
  where
  colNames = columnNamesRL (Proxy :: Proxy resultRL)
  whereResult = whereClauseFragments (Proxy :: Proxy whereRL) whereRec 1
  sql = "SELECT " <> intercalate ", " colNames
    <> " FROM " <> reflectSymbol (Proxy :: Proxy name)
    <> " WHERE " <> intercalate " AND " whereResult.sql
  values = whereResult.values

-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
-- CRUD operations
-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━


findById
  :: forall name cols row pkCol pkType r err
   . IsSymbol name
  => IsSymbol pkCol
  => TableRow (Table name cols) row
  => FindPrimaryKey (Table name cols) pkCol pkType
  => FieldToPGValue pkType
  => ReadForeign { | row }
  => pkType
  -> Proxy (Table name cols)
  -> Om.Om { postgresConnection :: PG.Connection | r } (parseError :: MultipleErrors | err) (Maybe { | row })
findById pk _ = do
  { postgresConnection } <- Om.ask
  maybeRow <- PG.queryOne (PG.SQL sql) [ fieldToPGValue pk ] postgresConnection # liftAff
  traverse parseRow maybeRow
  where
  sql = "SELECT * FROM " <> reflectSymbol (Proxy :: Proxy name)
    <> " WHERE " <> reflectSymbol (Proxy :: Proxy pkCol) <> " = $1"

create
  :: forall name cols colsRL insertableRL insertable requiredRL required
       optionalProvided missing userRow userRowRL row r err
   . IsSymbol name
  => RowToList cols colsRL
  => InsertableColumnsRL colsRL insertableRL
  => ListToRow insertableRL insertable
  => RequiredColumnsRL insertableRL requiredRL
  => ListToRow requiredRL required
  => Row.Union required optionalProvided userRow
  => Row.Union userRow missing insertable
  => RowToList userRow userRowRL
  => ColumnNamesRL userRowRL
  => RecordValuesRL userRowRL userRow
  => TableRow (Table name cols) row
  => ReadForeign { | row }
  => { | userRow }
  -> Proxy (Table name cols)
  -> Om.Om { postgresConnection :: PG.Connection | r } (parseError :: MultipleErrors | err) (Maybe { | row })
create rec _ = do
  { postgresConnection } <- Om.ask
  maybeRow <- PG.queryOne (PG.SQL sql) values postgresConnection # liftAff
  traverse parseRow maybeRow
  where
  colNames = columnNamesRL (Proxy :: Proxy userRowRL)
  placeholders = colNames # mapWithIndex \i _ -> "$" <> show (i + 1)
  sql = "INSERT INTO " <> reflectSymbol (Proxy :: Proxy name)
    <> " (" <> intercalate ", " colNames <> ")"
    <> " VALUES (" <> intercalate ", " placeholders <> ")"
    <> " RETURNING *"
  values = recordValuesRL (Proxy :: Proxy userRowRL) rec

updateById
  :: forall name cols row pkCol pkType setRow setRL r err
   . IsSymbol name
  => IsSymbol pkCol
  => TableRow (Table name cols) row
  => FindPrimaryKey (Table name cols) pkCol pkType
  => RowToList setRow setRL
  => ValidateSetColumnsRL setRL cols
  => SetClauseRL setRL
  => ColumnCountRL setRL
  => RecordValuesRL setRL setRow
  => FieldToPGValue pkType
  => ReadForeign { | row }
  => pkType
  -> { | setRow }
  -> Proxy (Table name cols)
  -> Om.Om { postgresConnection :: PG.Connection | r } (parseError :: MultipleErrors | err) (Maybe { | row })
updateById pk rec _ = do
  { postgresConnection } <- Om.ask
  maybeRow <- PG.queryOne (PG.SQL sql) values postgresConnection # liftAff
  traverse parseRow maybeRow
  where
  setClauses = setClauseRL (Proxy :: Proxy setRL) 1
  setCount = columnCountRL (Proxy :: Proxy setRL)
  sql = "UPDATE " <> reflectSymbol (Proxy :: Proxy name)
    <> " SET " <> intercalate ", " setClauses
    <> " WHERE " <> reflectSymbol (Proxy :: Proxy pkCol) <> " = $" <> show (setCount + 1)
    <> " RETURNING *"
  values = recordValuesRL (Proxy :: Proxy setRL) rec <> [ fieldToPGValue pk ]

deleteById
  :: forall name cols pkCol pkType r err
   . IsSymbol name
  => IsSymbol pkCol
  => FindPrimaryKey (Table name cols) pkCol pkType
  => FieldToPGValue pkType
  => pkType
  -> Proxy (Table name cols)
  -> Om.Om { postgresConnection :: PG.Connection | r } err Int
deleteById pk _ = do
  { postgresConnection } <- Om.ask
  PG.execute (PG.SQL sql) [ fieldToPGValue pk ] postgresConnection # liftAff
  where
  sql = "DELETE FROM " <> reflectSymbol (Proxy :: Proxy name)
    <> " WHERE " <> reflectSymbol (Proxy :: Proxy pkCol) <> " = $1"

-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
-- Query by column
-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

findBy
  :: forall @col name cols colEntry rest row colType r err
   . IsSymbol name
  => IsSymbol col
  => Row.Cons col colEntry rest cols
  => ExtractType colEntry colType
  => FieldToPGValue colType
  => TableRow (Table name cols) row
  => ReadForeign { | row }
  => colType
  -> Proxy (Table name cols)
  -> Om.Om { postgresConnection :: PG.Connection | r } (parseError :: MultipleErrors | err) (Array { | row })
findBy value _ = do
  { postgresConnection } <- Om.ask
  result <- PG.query (PG.SQL sql) [ fieldToPGValue value ] postgresConnection # liftAff
  traverse parseRow result.rows
  where
  sql = "SELECT * FROM " <> reflectSymbol (Proxy :: Proxy name)
    <> " WHERE " <> reflectSymbol (Proxy :: Proxy col) <> " = $1"

findOneBy
  :: forall @col name cols colEntry rest row colType r err
   . IsSymbol name
  => IsSymbol col
  => Row.Cons col colEntry rest cols
  => ExtractType colEntry colType
  => FieldToPGValue colType
  => TableRow (Table name cols) row
  => ReadForeign { | row }
  => colType
  -> Proxy (Table name cols)
  -> Om.Om { postgresConnection :: PG.Connection | r } (parseError :: MultipleErrors | err) (Maybe { | row })
findOneBy value _ = do
  { postgresConnection } <- Om.ask
  maybeRow <- PG.queryOne (PG.SQL sql) [ fieldToPGValue value ] postgresConnection # liftAff
  traverse parseRow maybeRow
  where
  sql = "SELECT * FROM " <> reflectSymbol (Proxy :: Proxy name)
    <> " WHERE " <> reflectSymbol (Proxy :: Proxy col) <> " = $1"

-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
-- Conditional queries
-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

findAllWhere
  :: forall name cols row whereRow whereRL r err
   . IsSymbol name
  => TableRow (Table name cols) row
  => RowToList whereRow whereRL
  => ValidateWhereColumnsRL whereRL cols
  => WhereClauseRL whereRL whereRow
  => ReadForeign { | row }
  => { | whereRow }
  -> Proxy (Table name cols)
  -> Om.Om { postgresConnection :: PG.Connection | r } (parseError :: MultipleErrors | err) (Array { | row })
findAllWhere whereRec _ = do
  { postgresConnection } <- Om.ask
  result <- PG.query (PG.SQL sql) values postgresConnection # liftAff
  traverse parseRow result.rows
  where
  whereResult = whereClauseFragments (Proxy :: Proxy whereRL) whereRec 1
  sql = "SELECT * FROM " <> reflectSymbol (Proxy :: Proxy name)
    <> " WHERE " <> intercalate " AND " whereResult.sql
  values = whereResult.values

findOneWhere
  :: forall name cols row whereRow whereRL r err
   . IsSymbol name
  => TableRow (Table name cols) row
  => RowToList whereRow whereRL
  => ValidateWhereColumnsRL whereRL cols
  => WhereClauseRL whereRL whereRow
  => ReadForeign { | row }
  => { | whereRow }
  -> Proxy (Table name cols)
  -> Om.Om { postgresConnection :: PG.Connection | r } (parseError :: MultipleErrors | err) (Maybe { | row })
findOneWhere whereRec _ = do
  { postgresConnection } <- Om.ask
  maybeRow <- PG.queryOne (PG.SQL sql) values postgresConnection # liftAff
  traverse parseRow maybeRow
  where
  whereResult = whereClauseFragments (Proxy :: Proxy whereRL) whereRec 1
  sql = "SELECT * FROM " <> reflectSymbol (Proxy :: Proxy name)
    <> " WHERE " <> intercalate " AND " whereResult.sql
  values = whereResult.values

-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
-- Counting
-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

count
  :: forall name cols r err
   . IsSymbol name
  => Proxy (Table name cols)
  -> Om.Om { postgresConnection :: PG.Connection | r } err Int
count _ = do
  { postgresConnection } <- Om.ask
  row <- PG.unsafe (PG.SQL sql) [] postgresConnection # liftAff
  pure (unsafeColumn @"count" row)
  where
  sql = "SELECT COUNT(*)::int AS count FROM " <> reflectSymbol (Proxy :: Proxy name)

countWhere
  :: forall name cols whereRow whereRL r err
   . IsSymbol name
  => RowToList whereRow whereRL
  => ValidateWhereColumnsRL whereRL cols
  => WhereClauseRL whereRL whereRow
  => { | whereRow }
  -> Proxy (Table name cols)
  -> Om.Om { postgresConnection :: PG.Connection | r } err Int
countWhere whereRec _ = do
  { postgresConnection } <- Om.ask
  row <- PG.unsafe (PG.SQL sql) values postgresConnection # liftAff
  pure (unsafeColumn @"count" row)
  where
  whereResult = whereClauseFragments (Proxy :: Proxy whereRL) whereRec 1
  sql = "SELECT COUNT(*)::int AS count FROM " <> reflectSymbol (Proxy :: Proxy name)
    <> " WHERE " <> intercalate " AND " whereResult.sql
  values = whereResult.values

-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
-- Existence
-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

exists
  :: forall name cols pkCol pkType r err
   . IsSymbol name
  => IsSymbol pkCol
  => FindPrimaryKey (Table name cols) pkCol pkType
  => FieldToPGValue pkType
  => pkType
  -> Proxy (Table name cols)
  -> Om.Om { postgresConnection :: PG.Connection | r } err Boolean
exists pk _ = do
  { postgresConnection } <- Om.ask
  row <- PG.unsafe (PG.SQL sql) [ fieldToPGValue pk ] postgresConnection # liftAff
  pure (unsafeColumn @"exists" row)
  where
  sql = "SELECT EXISTS(SELECT 1 FROM " <> reflectSymbol (Proxy :: Proxy name)
    <> " WHERE " <> reflectSymbol (Proxy :: Proxy pkCol) <> " = $1) AS exists"

existsWhere
  :: forall name cols whereRow whereRL r err
   . IsSymbol name
  => RowToList whereRow whereRL
  => ValidateWhereColumnsRL whereRL cols
  => WhereClauseRL whereRL whereRow
  => { | whereRow }
  -> Proxy (Table name cols)
  -> Om.Om { postgresConnection :: PG.Connection | r } err Boolean
existsWhere whereRec _ = do
  { postgresConnection } <- Om.ask
  row <- PG.unsafe (PG.SQL sql) values postgresConnection # liftAff
  pure (unsafeColumn @"exists" row)
  where
  whereResult = whereClauseFragments (Proxy :: Proxy whereRL) whereRec 1
  sql = "SELECT EXISTS(SELECT 1 FROM " <> reflectSymbol (Proxy :: Proxy name)
    <> " WHERE " <> intercalate " AND " whereResult.sql <> ") AS exists"
  values = whereResult.values

-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
-- Bulk insert
-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

createMany
  :: forall name cols colsRL insertableRL insertable requiredRL required
       optionalProvided missing userRow userRowRL row r err
   . IsSymbol name
  => RowToList cols colsRL
  => InsertableColumnsRL colsRL insertableRL
  => ListToRow insertableRL insertable
  => RequiredColumnsRL insertableRL requiredRL
  => ListToRow requiredRL required
  => Row.Union required optionalProvided userRow
  => Row.Union userRow missing insertable
  => RowToList userRow userRowRL
  => ColumnNamesRL userRowRL
  => ColumnCountRL userRowRL
  => RecordValuesRL userRowRL userRow
  => TableRow (Table name cols) row
  => ReadForeign { | row }
  => Array { | userRow }
  -> Proxy (Table name cols)
  -> Om.Om { postgresConnection :: PG.Connection | r } (parseError :: MultipleErrors | err) (Array { | row })
createMany [] _ = pure []
createMany recs _ = do
  { postgresConnection } <- Om.ask
  result <- PG.query (PG.SQL sql) values postgresConnection # liftAff
  traverse parseRow result.rows
  where
  colNames = columnNamesRL (Proxy :: Proxy userRowRL)
  colCount = columnCountRL (Proxy :: Proxy userRowRL)
  valueGroups = recs # mapWithIndex \i _ -> do
    let offset = i * colCount
    let placeholders = colNames # mapWithIndex \j _ -> "$" <> show (offset + j + 1)
    "(" <> intercalate ", " placeholders <> ")"
  sql = "INSERT INTO " <> reflectSymbol (Proxy :: Proxy name)
    <> " (" <> intercalate ", " colNames <> ")"
    <> " VALUES " <> intercalate ", " valueGroups
    <> " RETURNING *"
  values = recs >>= recordValuesRL (Proxy :: Proxy userRowRL)

-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
-- Upsert
-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

upsert
  :: forall name cols colsRL insertableRL insertable requiredRL required
       optionalProvided missing userRow userRowRL row pkCol pkType r err
   . IsSymbol name
  => IsSymbol pkCol
  => RowToList cols colsRL
  => InsertableColumnsRL colsRL insertableRL
  => ListToRow insertableRL insertable
  => RequiredColumnsRL insertableRL requiredRL
  => ListToRow requiredRL required
  => Row.Union required optionalProvided userRow
  => Row.Union userRow missing insertable
  => RowToList userRow userRowRL
  => ColumnNamesRL userRowRL
  => RecordValuesRL userRowRL userRow
  => FindPrimaryKey (Table name cols) pkCol pkType
  => TableRow (Table name cols) row
  => ReadForeign { | row }
  => { | userRow }
  -> Proxy (Table name cols)
  -> Om.Om { postgresConnection :: PG.Connection | r } (parseError :: MultipleErrors | err) (Maybe { | row })
upsert rec _ = do
  { postgresConnection } <- Om.ask
  maybeRow <- PG.queryOne (PG.SQL sql) values postgresConnection # liftAff
  traverse parseRow maybeRow
  where
  colNames = columnNamesRL (Proxy :: Proxy userRowRL)
  pkColName = reflectSymbol (Proxy :: Proxy pkCol)
  placeholders = colNames # mapWithIndex \i _ -> "$" <> show (i + 1)
  updateCols = filter (_ /= pkColName) colNames
  updateClauses = updateCols <#> \col -> col <> " = EXCLUDED." <> col
  sql = "INSERT INTO " <> reflectSymbol (Proxy :: Proxy name)
    <> " (" <> intercalate ", " colNames <> ")"
    <> " VALUES (" <> intercalate ", " placeholders <> ")"
    <> " ON CONFLICT (" <> pkColName <> ") DO UPDATE SET " <> intercalate ", " updateClauses
    <> " RETURNING *"
  values = recordValuesRL (Proxy :: Proxy userRowRL) rec

-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
-- Delete all rows
-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

deleteAll
  :: forall name cols r err
   . IsSymbol name
  => Proxy (Table name cols)
  -> Om.Om { postgresConnection :: PG.Connection | r } err Int
deleteAll _ = do
  { postgresConnection } <- Om.ask
  PG.execute (PG.SQL sql) [] postgresConnection # liftAff
  where
  sql = "DELETE FROM " <> reflectSymbol (Proxy :: Proxy name)

-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
-- Conditional mutations
-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

deleteWhere
  :: forall name cols whereRow whereRL r err
   . IsSymbol name
  => RowToList whereRow whereRL
  => ValidateWhereColumnsRL whereRL cols
  => WhereClauseRL whereRL whereRow
  => { | whereRow }
  -> Proxy (Table name cols)
  -> Om.Om { postgresConnection :: PG.Connection | r } err Int
deleteWhere whereRec _ = do
  { postgresConnection } <- Om.ask
  PG.execute (PG.SQL sql) values postgresConnection # liftAff
  where
  whereResult = whereClauseFragments (Proxy :: Proxy whereRL) whereRec 1
  sql = "DELETE FROM " <> reflectSymbol (Proxy :: Proxy name)
    <> " WHERE " <> intercalate " AND " whereResult.sql
  values = whereResult.values

updateWhere
  :: forall name cols row setRow setRL whereRow whereRL r err
   . IsSymbol name
  => TableRow (Table name cols) row
  => RowToList setRow setRL
  => ValidateSetColumnsRL setRL cols
  => SetClauseRL setRL
  => ColumnCountRL setRL
  => RecordValuesRL setRL setRow
  => RowToList whereRow whereRL
  => ValidateWhereColumnsRL whereRL cols
  => WhereClauseRL whereRL whereRow
  => ReadForeign { | row }
  => { | whereRow }
  -> { | setRow }
  -> Proxy (Table name cols)
  -> Om.Om { postgresConnection :: PG.Connection | r } (parseError :: MultipleErrors | err) (Array { | row })
updateWhere whereRec setRec _ = do
  { postgresConnection } <- Om.ask
  result <- PG.query (PG.SQL sql) values postgresConnection # liftAff
  traverse parseRow result.rows
  where
  setClauses = setClauseRL (Proxy :: Proxy setRL) 1
  setCount = columnCountRL (Proxy :: Proxy setRL)
  whereResult = whereClauseFragments (Proxy :: Proxy whereRL) whereRec (setCount + 1)
  sql = "UPDATE " <> reflectSymbol (Proxy :: Proxy name)
    <> " SET " <> intercalate ", " setClauses
    <> " WHERE " <> intercalate " AND " whereResult.sql
    <> " RETURNING *"
  values = recordValuesRL (Proxy :: Proxy setRL) setRec
    <> whereResult.values

-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
-- Create if not exists (ON CONFLICT DO NOTHING)
-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

createIfNotExists
  :: forall name cols colsRL insertableRL insertable requiredRL required
       optionalProvided missing userRow userRowRL row pkCol pkType r err
   . IsSymbol name
  => IsSymbol pkCol
  => RowToList cols colsRL
  => InsertableColumnsRL colsRL insertableRL
  => ListToRow insertableRL insertable
  => RequiredColumnsRL insertableRL requiredRL
  => ListToRow requiredRL required
  => Row.Union required optionalProvided userRow
  => Row.Union userRow missing insertable
  => RowToList userRow userRowRL
  => ColumnNamesRL userRowRL
  => RecordValuesRL userRowRL userRow
  => FindPrimaryKey (Table name cols) pkCol pkType
  => TableRow (Table name cols) row
  => ReadForeign { | row }
  => { | userRow }
  -> Proxy (Table name cols)
  -> Om.Om { postgresConnection :: PG.Connection | r } (parseError :: MultipleErrors | err) (Maybe { | row })
createIfNotExists rec _ = do
  { postgresConnection } <- Om.ask
  maybeRow <- PG.queryOne (PG.SQL sql) values postgresConnection # liftAff
  traverse parseRow maybeRow
  where
  colNames = columnNamesRL (Proxy :: Proxy userRowRL)
  pkColName = reflectSymbol (Proxy :: Proxy pkCol)
  placeholders = colNames # mapWithIndex \i _ -> "$" <> show (i + 1)
  sql = "INSERT INTO " <> reflectSymbol (Proxy :: Proxy name)
    <> " (" <> intercalate ", " colNames <> ")"
    <> " VALUES (" <> intercalate ", " placeholders <> ")"
    <> " ON CONFLICT (" <> pkColName <> ") DO NOTHING"
    <> " RETURNING *"
  values = recordValuesRL (Proxy :: Proxy userRowRL) rec

-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
-- Bulk upsert
-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

upsertMany
  :: forall name cols colsRL insertableRL insertable requiredRL required
       optionalProvided missing userRow userRowRL row pkCol pkType r err
   . IsSymbol name
  => IsSymbol pkCol
  => RowToList cols colsRL
  => InsertableColumnsRL colsRL insertableRL
  => ListToRow insertableRL insertable
  => RequiredColumnsRL insertableRL requiredRL
  => ListToRow requiredRL required
  => Row.Union required optionalProvided userRow
  => Row.Union userRow missing insertable
  => RowToList userRow userRowRL
  => ColumnNamesRL userRowRL
  => ColumnCountRL userRowRL
  => RecordValuesRL userRowRL userRow
  => FindPrimaryKey (Table name cols) pkCol pkType
  => TableRow (Table name cols) row
  => ReadForeign { | row }
  => Array { | userRow }
  -> Proxy (Table name cols)
  -> Om.Om { postgresConnection :: PG.Connection | r } (parseError :: MultipleErrors | err) (Array { | row })
upsertMany [] _ = pure []
upsertMany recs _ = do
  { postgresConnection } <- Om.ask
  result <- PG.query (PG.SQL sql) values postgresConnection # liftAff
  traverse parseRow result.rows
  where
  colNames = columnNamesRL (Proxy :: Proxy userRowRL)
  colCount = columnCountRL (Proxy :: Proxy userRowRL)
  pkColName = reflectSymbol (Proxy :: Proxy pkCol)
  updateCols = filter (_ /= pkColName) colNames
  updateClauses = updateCols <#> \col -> col <> " = EXCLUDED." <> col
  valueGroups = recs # mapWithIndex \i _ -> do
    let offset = i * colCount
    let placeholders = colNames # mapWithIndex \j _ -> "$" <> show (offset + j + 1)
    "(" <> intercalate ", " placeholders <> ")"
  sql = "INSERT INTO " <> reflectSymbol (Proxy :: Proxy name)
    <> " (" <> intercalate ", " colNames <> ")"
    <> " VALUES " <> intercalate ", " valueGroups
    <> " ON CONFLICT (" <> pkColName <> ") DO UPDATE SET " <> intercalate ", " updateClauses
    <> " RETURNING *"
  values = recs >>= recordValuesRL (Proxy :: Proxy userRowRL)

-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
-- Find by multiple primary keys
-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

findByIdIn
  :: forall name cols row pkCol pkType r err
   . IsSymbol name
  => IsSymbol pkCol
  => TableRow (Table name cols) row
  => FindPrimaryKey (Table name cols) pkCol pkType
  => FieldToPGValue pkType
  => ReadForeign { | row }
  => Array pkType
  -> Proxy (Table name cols)
  -> Om.Om { postgresConnection :: PG.Connection | r } (parseError :: MultipleErrors | err) (Array { | row })
findByIdIn [] _ = pure []
findByIdIn pks _ = do
  { postgresConnection } <- Om.ask
  result <- PG.query (PG.SQL sql) [ PG.unsafePGValue pks ] postgresConnection # liftAff
  traverse parseRow result.rows
  where
  sql = "SELECT * FROM " <> reflectSymbol (Proxy :: Proxy name)
    <> " WHERE " <> reflectSymbol (Proxy :: Proxy pkCol) <> " = ANY($1)"

-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
-- Composable join combinator
-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

join
  :: forall child source
   . Proxy child
  -> source
  -> source /\ Proxy child
join _ s = s /\ Proxy

-- Extract the root (leftmost) table from a join tree
class JoinRoot :: Type -> Symbol -> Row Type -> Constraint
class JoinRoot source name cols | source -> name cols

instance JoinRoot (Proxy (Table name cols)) name cols
instance JoinRoot left name cols => JoinRoot (left /\ right) name cols

-- Collect subquery SQL fragments from a join tree
class JoinSubqueries :: Type -> Symbol -> Constraint
class JoinSubqueries source rootName where
  joinSubqueries :: Proxy source -> Proxy rootName -> Array String

instance JoinSubqueries (Proxy (Table name cols)) rootName where
  joinSubqueries _ _ = []

instance
  ( JoinSubqueries left rootName
  , IsSymbol childName
  , IsSymbol localCol
  , IsSymbol parentCol
  , FindForeignKeyTo (Table childName childCols) rootName localCol parentCol
  ) =>
  JoinSubqueries (left /\ Proxy (Table childName childCols)) rootName where
  joinSubqueries _ rootProxy = joinSubqueries (Proxy :: Proxy left) rootProxy
    <> [ "COALESCE((SELECT json_agg(to_jsonb(c.*)) FROM "
         <> childTbl <> " c WHERE c." <> localC <> " = p." <> parentC
         <> "), '[]'::json) AS \"" <> childTbl <> "\""
       ]
    where
    childTbl = reflectSymbol (Proxy :: Proxy childName)
    localC = reflectSymbol (Proxy :: Proxy localCol)
    parentC = reflectSymbol (Proxy :: Proxy parentCol)

-- Compute the result row type from a join tree
class JoinResult :: Type -> Row Type -> Constraint
class JoinResult source result | source -> result

instance TableRow (Table name cols) row => JoinResult (Proxy (Table name cols)) row

instance
  ( JoinResult left innerResult
  , IsSymbol childName
  , TableRow (Table childName childCols) childRow
  , Row.Cons childName (Array { | childRow }) innerResult result
  , Row.Lacks childName innerResult
  ) =>
  JoinResult (left /\ Proxy (Table childName childCols)) result

findAll
  :: forall source rootName rootCols result r err
   . JoinRoot source rootName rootCols
  => JoinSubqueries source rootName
  => JoinResult source result
  => IsSymbol rootName
  => ReadForeign { | result }
  => source
  -> Om.Om { postgresConnection :: PG.Connection | r } (parseError :: MultipleErrors | err) (Array { | result })
findAll _ = do
  { postgresConnection } <- Om.ask
  result <- PG.query (PG.SQL sql) [] postgresConnection # liftAff
  traverse parseRow result.rows
  where
  rootTbl = reflectSymbol (Proxy :: Proxy rootName)
  subs = joinSubqueries (Proxy :: Proxy source) (Proxy :: Proxy rootName)
  selectCols = case subs of
    [] -> "p.*"
    _ -> "p.*, " <> intercalate ", " subs
  sql = "SELECT " <> selectCols <> " FROM " <> rootTbl <> " p"

-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
-- Belongs-to join (many-to-one via row_to_json)
-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

findWith
  :: forall childName childCols parentName parentCols
       childRow parentRow localCol parentCol rest result r err
   . IsSymbol childName
  => IsSymbol parentName
  => IsSymbol localCol
  => IsSymbol parentCol
  => TableRow (Table childName childCols) childRow
  => TableRow (Table parentName parentCols) parentRow
  => FindForeignKeyTo (Table childName childCols) parentName localCol parentCol
  => Row.Cons parentName { | parentRow } () rest
  => Row.Cons childName { | childRow } rest result
  => ReadForeign { | result }
  => Proxy (Table childName childCols)
  -> Proxy (Table parentName parentCols)
  -> Om.Om { postgresConnection :: PG.Connection | r } (parseError :: MultipleErrors | err) (Array { | result })
findWith _ _ = do
  { postgresConnection } <- Om.ask
  result <- PG.query (PG.SQL sql) [] postgresConnection # liftAff
  traverse parseRow result.rows
  where
  childTbl = reflectSymbol (Proxy :: Proxy childName)
  parentTbl = reflectSymbol (Proxy :: Proxy parentName)
  localC = reflectSymbol (Proxy :: Proxy localCol)
  parentC = reflectSymbol (Proxy :: Proxy parentCol)
  sql = "SELECT row_to_json(c.*) AS \"" <> childTbl
    <> "\", row_to_json(p.*) AS \"" <> parentTbl <> "\""
    <> " FROM " <> childTbl <> " c"
    <> " INNER JOIN " <> parentTbl <> " p ON c." <> localC <> " = p." <> parentC

findByIdWith
  :: forall childName childCols parentName parentCols
       childRow parentRow localCol parentCol pkCol pkType rest result r err
   . IsSymbol childName
  => IsSymbol parentName
  => IsSymbol localCol
  => IsSymbol parentCol
  => IsSymbol pkCol
  => TableRow (Table childName childCols) childRow
  => TableRow (Table parentName parentCols) parentRow
  => FindForeignKeyTo (Table childName childCols) parentName localCol parentCol
  => FindPrimaryKey (Table childName childCols) pkCol pkType
  => FieldToPGValue pkType
  => Row.Cons parentName { | parentRow } () rest
  => Row.Cons childName { | childRow } rest result
  => ReadForeign { | result }
  => pkType
  -> Proxy (Table childName childCols)
  -> Proxy (Table parentName parentCols)
  -> Om.Om { postgresConnection :: PG.Connection | r } (parseError :: MultipleErrors | err) (Maybe { | result })
findByIdWith pk _ _ = do
  { postgresConnection } <- Om.ask
  maybeRow <- PG.queryOne (PG.SQL sql) [ fieldToPGValue pk ] postgresConnection # liftAff
  traverse parseRow maybeRow
  where
  childTbl = reflectSymbol (Proxy :: Proxy childName)
  parentTbl = reflectSymbol (Proxy :: Proxy parentName)
  localC = reflectSymbol (Proxy :: Proxy localCol)
  parentC = reflectSymbol (Proxy :: Proxy parentCol)
  pkColName = reflectSymbol (Proxy :: Proxy pkCol)
  sql = "SELECT row_to_json(c.*) AS \"" <> childTbl
    <> "\", row_to_json(p.*) AS \"" <> parentTbl <> "\""
    <> " FROM " <> childTbl <> " c"
    <> " INNER JOIN " <> parentTbl <> " p ON c." <> localC <> " = p." <> parentC
    <> " WHERE c." <> pkColName <> " = $1"

findWithWhere
  :: forall childName childCols parentName parentCols
       childRow parentRow localCol parentCol rest result
       whereRow whereRL r err
   . IsSymbol childName
  => IsSymbol parentName
  => IsSymbol localCol
  => IsSymbol parentCol
  => TableRow (Table childName childCols) childRow
  => TableRow (Table parentName parentCols) parentRow
  => FindForeignKeyTo (Table childName childCols) parentName localCol parentCol
  => Row.Cons parentName { | parentRow } () rest
  => Row.Cons childName { | childRow } rest result
  => RowToList whereRow whereRL
  => ValidateWhereColumnsRL whereRL childCols
  => WhereClauseRL whereRL whereRow
  => ReadForeign { | result }
  => { | whereRow }
  -> Proxy (Table childName childCols)
  -> Proxy (Table parentName parentCols)
  -> Om.Om { postgresConnection :: PG.Connection | r } (parseError :: MultipleErrors | err) (Array { | result })
findWithWhere whereRec _ _ = do
  { postgresConnection } <- Om.ask
  result <- PG.query (PG.SQL sql) values postgresConnection # liftAff
  traverse parseRow result.rows
  where
  childTbl = reflectSymbol (Proxy :: Proxy childName)
  parentTbl = reflectSymbol (Proxy :: Proxy parentName)
  localC = reflectSymbol (Proxy :: Proxy localCol)
  parentC = reflectSymbol (Proxy :: Proxy parentCol)
  whereResult = whereClauseFragments (Proxy :: Proxy whereRL) whereRec 1
  sql = "SELECT row_to_json(c.*) AS \"" <> childTbl
    <> "\", row_to_json(p.*) AS \"" <> parentTbl <> "\""
    <> " FROM " <> childTbl <> " c"
    <> " INNER JOIN " <> parentTbl <> " p ON c." <> localC <> " = p." <> parentC
    <> " WHERE " <> intercalate " AND " (whereResult.sql <#> \clause -> "c." <> clause)
  values = whereResult.values

-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
-- Has-many include (one-to-many via json_agg subquery)
-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

findIncluding
  :: forall @label parentName parentCols childName childCols
       parentRow childRow localCol parentCol result r err
   . IsSymbol label
  => IsSymbol parentName
  => IsSymbol childName
  => IsSymbol localCol
  => IsSymbol parentCol
  => TableRow (Table parentName parentCols) parentRow
  => TableRow (Table childName childCols) childRow
  => FindForeignKeyTo (Table childName childCols) parentName localCol parentCol
  => Row.Cons label (Array { | childRow }) parentRow result
  => Row.Lacks label parentRow
  => ReadForeign { | result }
  => Proxy (Table parentName parentCols)
  -> Proxy (Table childName childCols)
  -> Om.Om { postgresConnection :: PG.Connection | r } (parseError :: MultipleErrors | err) (Array { | result })
findIncluding _ _ = do
  { postgresConnection } <- Om.ask
  result <- PG.query (PG.SQL sql) [] postgresConnection # liftAff
  traverse parseRow result.rows
  where
  parentTbl = reflectSymbol (Proxy :: Proxy parentName)
  childTbl = reflectSymbol (Proxy :: Proxy childName)
  localC = reflectSymbol (Proxy :: Proxy localCol)
  parentC = reflectSymbol (Proxy :: Proxy parentCol)
  lbl = reflectSymbol (Proxy :: Proxy label)
  sql = "SELECT p.*, COALESCE((SELECT json_agg(to_jsonb(c.*)) FROM "
    <> childTbl <> " c WHERE c." <> localC <> " = p." <> parentC
    <> "), '[]'::json) AS \"" <> lbl <> "\""
    <> " FROM " <> parentTbl <> " p"

findByIdIncluding
  :: forall @label parentName parentCols childName childCols
       parentRow childRow localCol parentCol pkCol pkType result r err
   . IsSymbol label
  => IsSymbol parentName
  => IsSymbol childName
  => IsSymbol localCol
  => IsSymbol parentCol
  => IsSymbol pkCol
  => TableRow (Table parentName parentCols) parentRow
  => TableRow (Table childName childCols) childRow
  => FindForeignKeyTo (Table childName childCols) parentName localCol parentCol
  => FindPrimaryKey (Table parentName parentCols) pkCol pkType
  => FieldToPGValue pkType
  => Row.Cons label (Array { | childRow }) parentRow result
  => Row.Lacks label parentRow
  => ReadForeign { | result }
  => pkType
  -> Proxy (Table parentName parentCols)
  -> Proxy (Table childName childCols)
  -> Om.Om { postgresConnection :: PG.Connection | r } (parseError :: MultipleErrors | err) (Maybe { | result })
findByIdIncluding pk _ _ = do
  { postgresConnection } <- Om.ask
  maybeRow <- PG.queryOne (PG.SQL sql) [ fieldToPGValue pk ] postgresConnection # liftAff
  traverse parseRow maybeRow
  where
  parentTbl = reflectSymbol (Proxy :: Proxy parentName)
  childTbl = reflectSymbol (Proxy :: Proxy childName)
  localC = reflectSymbol (Proxy :: Proxy localCol)
  parentC = reflectSymbol (Proxy :: Proxy parentCol)
  pkColName = reflectSymbol (Proxy :: Proxy pkCol)
  lbl = reflectSymbol (Proxy :: Proxy label)
  sql = "SELECT p.*, COALESCE((SELECT json_agg(to_jsonb(c.*)) FROM "
    <> childTbl <> " c WHERE c." <> localC <> " = p." <> parentC
    <> "), '[]'::json) AS \"" <> lbl <> "\""
    <> " FROM " <> parentTbl <> " p"
    <> " WHERE p." <> pkColName <> " = $1"

findIncludingWhere
  :: forall @label parentName parentCols childName childCols
       parentRow childRow localCol parentCol result
       whereRow whereRL r err
   . IsSymbol label
  => IsSymbol parentName
  => IsSymbol childName
  => IsSymbol localCol
  => IsSymbol parentCol
  => TableRow (Table parentName parentCols) parentRow
  => TableRow (Table childName childCols) childRow
  => FindForeignKeyTo (Table childName childCols) parentName localCol parentCol
  => Row.Cons label (Array { | childRow }) parentRow result
  => Row.Lacks label parentRow
  => RowToList whereRow whereRL
  => ValidateWhereColumnsRL whereRL parentCols
  => WhereClauseRL whereRL whereRow
  => ReadForeign { | result }
  => { | whereRow }
  -> Proxy (Table parentName parentCols)
  -> Proxy (Table childName childCols)
  -> Om.Om { postgresConnection :: PG.Connection | r } (parseError :: MultipleErrors | err) (Array { | result })
findIncludingWhere whereRec _ _ = do
  { postgresConnection } <- Om.ask
  result <- PG.query (PG.SQL sql) values postgresConnection # liftAff
  traverse parseRow result.rows
  where
  parentTbl = reflectSymbol (Proxy :: Proxy parentName)
  childTbl = reflectSymbol (Proxy :: Proxy childName)
  localC = reflectSymbol (Proxy :: Proxy localCol)
  parentC = reflectSymbol (Proxy :: Proxy parentCol)
  lbl = reflectSymbol (Proxy :: Proxy label)
  whereResult = whereClauseFragments (Proxy :: Proxy whereRL) whereRec 1
  sql = "SELECT p.*, COALESCE((SELECT json_agg(to_jsonb(c.*)) FROM "
    <> childTbl <> " c WHERE c." <> localC <> " = p." <> parentC
    <> "), '[]'::json) AS \"" <> lbl <> "\""
    <> " FROM " <> parentTbl <> " p"
    <> " WHERE " <> intercalate " AND " (whereResult.sql <#> \clause -> "p." <> clause)
  values = whereResult.values

-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
-- Cursor-based pagination
-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

type Page row =
  { items :: Array { | row }
  , hasMore :: Boolean
  }

findFirst
  :: forall @col name cols colEntry rest row colType r err
   . IsSymbol name
  => IsSymbol col
  => Row.Cons col colEntry rest cols
  => ExtractType colEntry colType
  => TableRow (Table name cols) row
  => ReadForeign { | row }
  => Int
  -> Proxy (Table name cols)
  -> Om.Om { postgresConnection :: PG.Connection | r } (parseError :: MultipleErrors | err) (Page row)
findFirst limit _ = do
  { postgresConnection } <- Om.ask
  result <- PG.query (PG.SQL sql) [ PG.unsafePGValue (limit + 1) ] postgresConnection # liftAff
  allRows <- traverse parseRow result.rows
  pure { items: take limit allRows, hasMore: length allRows > limit }
  where
  sql = "SELECT * FROM " <> reflectSymbol (Proxy :: Proxy name)
    <> " ORDER BY " <> reflectSymbol (Proxy :: Proxy col) <> " ASC"
    <> " LIMIT $1"

findAfter
  :: forall @col name cols colEntry rest row colType r err
   . IsSymbol name
  => IsSymbol col
  => Row.Cons col colEntry rest cols
  => ExtractType colEntry colType
  => FieldToPGValue colType
  => TableRow (Table name cols) row
  => ReadForeign { | row }
  => colType
  -> Int
  -> Proxy (Table name cols)
  -> Om.Om { postgresConnection :: PG.Connection | r } (parseError :: MultipleErrors | err) (Page row)
findAfter cursor limit _ = do
  { postgresConnection } <- Om.ask
  result <- PG.query (PG.SQL sql) [ fieldToPGValue cursor, PG.unsafePGValue (limit + 1) ] postgresConnection # liftAff
  allRows <- traverse parseRow result.rows
  pure { items: take limit allRows, hasMore: length allRows > limit }
  where
  sql = "SELECT * FROM " <> reflectSymbol (Proxy :: Proxy name)
    <> " WHERE " <> reflectSymbol (Proxy :: Proxy col) <> " > $1"
    <> " ORDER BY " <> reflectSymbol (Proxy :: Proxy col) <> " ASC"
    <> " LIMIT $2"

findBefore
  :: forall @col name cols colEntry rest row colType r err
   . IsSymbol name
  => IsSymbol col
  => Row.Cons col colEntry rest cols
  => ExtractType colEntry colType
  => FieldToPGValue colType
  => TableRow (Table name cols) row
  => ReadForeign { | row }
  => colType
  -> Int
  -> Proxy (Table name cols)
  -> Om.Om { postgresConnection :: PG.Connection | r } (parseError :: MultipleErrors | err) (Page row)
findBefore cursor limit _ = do
  { postgresConnection } <- Om.ask
  result <- PG.query (PG.SQL sql) [ fieldToPGValue cursor, PG.unsafePGValue (limit + 1) ] postgresConnection # liftAff
  allRows <- traverse parseRow result.rows
  pure { items: take limit allRows, hasMore: length allRows > limit }
  where
  sql = "SELECT * FROM " <> reflectSymbol (Proxy :: Proxy name)
    <> " WHERE " <> reflectSymbol (Proxy :: Proxy col) <> " < $1"
    <> " ORDER BY " <> reflectSymbol (Proxy :: Proxy col) <> " DESC"
    <> " LIMIT $2"

findFirstWhere
  :: forall @col name cols colEntry rest row colType whereRow whereRL r err
   . IsSymbol name
  => IsSymbol col
  => Row.Cons col colEntry rest cols
  => ExtractType colEntry colType
  => TableRow (Table name cols) row
  => RowToList whereRow whereRL
  => ValidateWhereColumnsRL whereRL cols
  => WhereClauseRL whereRL whereRow
  => ReadForeign { | row }
  => { | whereRow }
  -> Int
  -> Proxy (Table name cols)
  -> Om.Om { postgresConnection :: PG.Connection | r } (parseError :: MultipleErrors | err) (Page row)
findFirstWhere whereRec limit _ = do
  { postgresConnection } <- Om.ask
  result <- PG.query (PG.SQL sql) values postgresConnection # liftAff
  allRows <- traverse parseRow result.rows
  pure { items: take limit allRows, hasMore: length allRows > limit }
  where
  whereResult = whereClauseFragments (Proxy :: Proxy whereRL) whereRec 1
  sql = "SELECT * FROM " <> reflectSymbol (Proxy :: Proxy name)
    <> " WHERE " <> intercalate " AND " whereResult.sql
    <> " ORDER BY " <> reflectSymbol (Proxy :: Proxy col) <> " ASC"
    <> " LIMIT $" <> show whereResult.nextIdx
  values = whereResult.values
    <> [ PG.unsafePGValue (limit + 1) ]

findAfterWhere
  :: forall @col name cols colEntry rest row colType whereRow whereRL r err
   . IsSymbol name
  => IsSymbol col
  => Row.Cons col colEntry rest cols
  => ExtractType colEntry colType
  => FieldToPGValue colType
  => TableRow (Table name cols) row
  => RowToList whereRow whereRL
  => ValidateWhereColumnsRL whereRL cols
  => WhereClauseRL whereRL whereRow
  => ReadForeign { | row }
  => { | whereRow }
  -> colType
  -> Int
  -> Proxy (Table name cols)
  -> Om.Om { postgresConnection :: PG.Connection | r } (parseError :: MultipleErrors | err) (Page row)
findAfterWhere whereRec cursor limit _ = do
  { postgresConnection } <- Om.ask
  result <- PG.query (PG.SQL sql) values postgresConnection # liftAff
  allRows <- traverse parseRow result.rows
  pure { items: take limit allRows, hasMore: length allRows > limit }
  where
  whereResult = whereClauseFragments (Proxy :: Proxy whereRL) whereRec 1
  cursorIdx = whereResult.nextIdx
  limitIdx = whereResult.nextIdx + 1
  sql = "SELECT * FROM " <> reflectSymbol (Proxy :: Proxy name)
    <> " WHERE " <> intercalate " AND " whereResult.sql
    <> " AND " <> reflectSymbol (Proxy :: Proxy col) <> " > $" <> show cursorIdx
    <> " ORDER BY " <> reflectSymbol (Proxy :: Proxy col) <> " ASC"
    <> " LIMIT $" <> show limitIdx
  values = whereResult.values
    <> [ fieldToPGValue cursor, PG.unsafePGValue (limit + 1) ]


-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
-- Ordering
-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

data OrderDir = Asc | Desc

orderDirSQL :: OrderDir -> String
orderDirSQL Asc = "ASC"
orderDirSQL Desc = "DESC"

findOrdered
  :: forall @col name cols colEntry rest row r err
   . IsSymbol name
  => IsSymbol col
  => Row.Cons col colEntry rest cols
  => TableRow (Table name cols) row
  => ReadForeign { | row }
  => OrderDir
  -> Proxy (Table name cols)
  -> Om.Om { postgresConnection :: PG.Connection | r } (parseError :: MultipleErrors | err) (Array { | row })
findOrdered dir _ = do
  { postgresConnection } <- Om.ask
  result <- PG.query (PG.SQL sql) [] postgresConnection # liftAff
  traverse parseRow result.rows
  where
  sql = "SELECT * FROM " <> reflectSymbol (Proxy :: Proxy name)
    <> " ORDER BY " <> reflectSymbol (Proxy :: Proxy col) <> " " <> orderDirSQL dir

findWhereOrdered
  :: forall @col name cols colEntry rest row whereRow whereRL r err
   . IsSymbol name
  => IsSymbol col
  => Row.Cons col colEntry rest cols
  => TableRow (Table name cols) row
  => RowToList whereRow whereRL
  => ValidateWhereColumnsRL whereRL cols
  => WhereClauseRL whereRL whereRow
  => ReadForeign { | row }
  => { | whereRow }
  -> OrderDir
  -> Proxy (Table name cols)
  -> Om.Om { postgresConnection :: PG.Connection | r } (parseError :: MultipleErrors | err) (Array { | row })
findWhereOrdered whereRec dir _ = do
  { postgresConnection } <- Om.ask
  result <- PG.query (PG.SQL sql) values postgresConnection # liftAff
  traverse parseRow result.rows
  where
  whereResult = whereClauseFragments (Proxy :: Proxy whereRL) whereRec 1
  sql = "SELECT * FROM " <> reflectSymbol (Proxy :: Proxy name)
    <> " WHERE " <> intercalate " AND " whereResult.sql
    <> " ORDER BY " <> reflectSymbol (Proxy :: Proxy col) <> " " <> orderDirSQL dir
  values = whereResult.values

findWhereLimited
  :: forall @col name cols colEntry rest row whereRow whereRL r err
   . IsSymbol name
  => IsSymbol col
  => Row.Cons col colEntry rest cols
  => TableRow (Table name cols) row
  => RowToList whereRow whereRL
  => ValidateWhereColumnsRL whereRL cols
  => WhereClauseRL whereRL whereRow
  => ReadForeign { | row }
  => { | whereRow }
  -> OrderDir
  -> { limit :: Int, offset :: Int }
  -> Proxy (Table name cols)
  -> Om.Om { postgresConnection :: PG.Connection | r } (parseError :: MultipleErrors | err) (Array { | row })
findWhereLimited whereRec dir opts _ = do
  { postgresConnection } <- Om.ask
  result <- PG.query (PG.SQL sql) values postgresConnection # liftAff
  traverse parseRow result.rows
  where
  whereResult = whereClauseFragments (Proxy :: Proxy whereRL) whereRec 1
  limitIdx = whereResult.nextIdx
  offsetIdx = whereResult.nextIdx + 1
  sql = "SELECT * FROM " <> reflectSymbol (Proxy :: Proxy name)
    <> " WHERE " <> intercalate " AND " whereResult.sql
    <> " ORDER BY " <> reflectSymbol (Proxy :: Proxy col) <> " " <> orderDirSQL dir
    <> " LIMIT $" <> show limitIdx
    <> " OFFSET $" <> show offsetIdx
  values = whereResult.values
    <> [ PG.unsafePGValue opts.limit, PG.unsafePGValue opts.offset ]

-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
-- Aggregations
-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

sumOf
  :: forall @col name cols colEntry rest colType r err
   . IsSymbol name
  => IsSymbol col
  => Row.Cons col colEntry rest cols
  => ExtractType colEntry colType
  => Proxy (Table name cols)
  -> Om.Om { postgresConnection :: PG.Connection | r } err Number
sumOf _ = do
  { postgresConnection } <- Om.ask
  row <- PG.unsafe (PG.SQL sql) [] postgresConnection # liftAff
  pure (unsafeColumn @"result" row)
  where
  sql = "SELECT COALESCE(SUM(" <> reflectSymbol (Proxy :: Proxy col)
    <> "), 0)::float8 AS result FROM " <> reflectSymbol (Proxy :: Proxy name)

sumOfWhere
  :: forall @col name cols colEntry rest colType whereRow whereRL r err
   . IsSymbol name
  => IsSymbol col
  => Row.Cons col colEntry rest cols
  => ExtractType colEntry colType
  => RowToList whereRow whereRL
  => ValidateWhereColumnsRL whereRL cols
  => WhereClauseRL whereRL whereRow
  => { | whereRow }
  -> Proxy (Table name cols)
  -> Om.Om { postgresConnection :: PG.Connection | r } err Number
sumOfWhere whereRec _ = do
  { postgresConnection } <- Om.ask
  row <- PG.unsafe (PG.SQL sql) values postgresConnection # liftAff
  pure (unsafeColumn @"result" row)
  where
  whereResult = whereClauseFragments (Proxy :: Proxy whereRL) whereRec 1
  sql = "SELECT COALESCE(SUM(" <> reflectSymbol (Proxy :: Proxy col)
    <> "), 0)::float8 AS result FROM " <> reflectSymbol (Proxy :: Proxy name)
    <> " WHERE " <> intercalate " AND " whereResult.sql
  values = whereResult.values

avgOf
  :: forall @col name cols colEntry rest colType r err
   . IsSymbol name
  => IsSymbol col
  => Row.Cons col colEntry rest cols
  => ExtractType colEntry colType
  => Proxy (Table name cols)
  -> Om.Om { postgresConnection :: PG.Connection | r } err (Maybe Number)
avgOf _ = do
  { postgresConnection } <- Om.ask
  maybeRow <- PG.queryOne (PG.SQL sql) [] postgresConnection # liftAff
  pure (maybeRow <#> \row -> unsafeColumn @"result" row)
  where
  sql = "SELECT AVG(" <> reflectSymbol (Proxy :: Proxy col)
    <> ")::float8 AS result FROM " <> reflectSymbol (Proxy :: Proxy name)
    <> " HAVING AVG(" <> reflectSymbol (Proxy :: Proxy col) <> ") IS NOT NULL"

avgOfWhere
  :: forall @col name cols colEntry rest colType whereRow whereRL r err
   . IsSymbol name
  => IsSymbol col
  => Row.Cons col colEntry rest cols
  => ExtractType colEntry colType
  => RowToList whereRow whereRL
  => ValidateWhereColumnsRL whereRL cols
  => WhereClauseRL whereRL whereRow
  => { | whereRow }
  -> Proxy (Table name cols)
  -> Om.Om { postgresConnection :: PG.Connection | r } err (Maybe Number)
avgOfWhere whereRec _ = do
  { postgresConnection } <- Om.ask
  maybeRow <- PG.queryOne (PG.SQL sql) values postgresConnection # liftAff
  pure (maybeRow <#> \row -> unsafeColumn @"result" row)
  where
  whereResult = whereClauseFragments (Proxy :: Proxy whereRL) whereRec 1
  sql = "SELECT AVG(" <> reflectSymbol (Proxy :: Proxy col)
    <> ")::float8 AS result FROM " <> reflectSymbol (Proxy :: Proxy name)
    <> " WHERE " <> intercalate " AND " whereResult.sql
    <> " HAVING AVG(" <> reflectSymbol (Proxy :: Proxy col) <> ") IS NOT NULL"
  values = whereResult.values

minOf
  :: forall @col name cols colEntry rest colType r err
   . IsSymbol name
  => IsSymbol col
  => Row.Cons col colEntry rest cols
  => ExtractType colEntry colType
  => ReadForeign colType
  => Proxy (Table name cols)
  -> Om.Om { postgresConnection :: PG.Connection | r } (parseError :: MultipleErrors | err) (Maybe colType)
minOf _ = do
  { postgresConnection } <- Om.ask
  maybeRow <- PG.queryOne (PG.SQL sql) [] postgresConnection # liftAff
  traverse (\row -> parseRow row :: Om.Om _ _ { result :: colType }) maybeRow
    <#> map _.result
  where
  sql = "SELECT MIN(" <> reflectSymbol (Proxy :: Proxy col)
    <> ") AS result FROM " <> reflectSymbol (Proxy :: Proxy name)
    <> " HAVING MIN(" <> reflectSymbol (Proxy :: Proxy col) <> ") IS NOT NULL"

minOfWhere
  :: forall @col name cols colEntry rest colType whereRow whereRL r err
   . IsSymbol name
  => IsSymbol col
  => Row.Cons col colEntry rest cols
  => ExtractType colEntry colType
  => ReadForeign colType
  => RowToList whereRow whereRL
  => ValidateWhereColumnsRL whereRL cols
  => WhereClauseRL whereRL whereRow
  => { | whereRow }
  -> Proxy (Table name cols)
  -> Om.Om { postgresConnection :: PG.Connection | r } (parseError :: MultipleErrors | err) (Maybe colType)
minOfWhere whereRec _ = do
  { postgresConnection } <- Om.ask
  maybeRow <- PG.queryOne (PG.SQL sql) values postgresConnection # liftAff
  traverse (\row -> parseRow row :: Om.Om _ _ { result :: colType }) maybeRow
    <#> map _.result
  where
  whereResult = whereClauseFragments (Proxy :: Proxy whereRL) whereRec 1
  sql = "SELECT MIN(" <> reflectSymbol (Proxy :: Proxy col)
    <> ") AS result FROM " <> reflectSymbol (Proxy :: Proxy name)
    <> " WHERE " <> intercalate " AND " whereResult.sql
    <> " HAVING MIN(" <> reflectSymbol (Proxy :: Proxy col) <> ") IS NOT NULL"
  values = whereResult.values

maxOf
  :: forall @col name cols colEntry rest colType r err
   . IsSymbol name
  => IsSymbol col
  => Row.Cons col colEntry rest cols
  => ExtractType colEntry colType
  => ReadForeign colType
  => Proxy (Table name cols)
  -> Om.Om { postgresConnection :: PG.Connection | r } (parseError :: MultipleErrors | err) (Maybe colType)
maxOf _ = do
  { postgresConnection } <- Om.ask
  maybeRow <- PG.queryOne (PG.SQL sql) [] postgresConnection # liftAff
  traverse (\row -> parseRow row :: Om.Om _ _ { result :: colType }) maybeRow
    <#> map _.result
  where
  sql = "SELECT MAX(" <> reflectSymbol (Proxy :: Proxy col)
    <> ") AS result FROM " <> reflectSymbol (Proxy :: Proxy name)
    <> " HAVING MAX(" <> reflectSymbol (Proxy :: Proxy col) <> ") IS NOT NULL"

maxOfWhere
  :: forall @col name cols colEntry rest colType whereRow whereRL r err
   . IsSymbol name
  => IsSymbol col
  => Row.Cons col colEntry rest cols
  => ExtractType colEntry colType
  => ReadForeign colType
  => RowToList whereRow whereRL
  => ValidateWhereColumnsRL whereRL cols
  => WhereClauseRL whereRL whereRow
  => { | whereRow }
  -> Proxy (Table name cols)
  -> Om.Om { postgresConnection :: PG.Connection | r } (parseError :: MultipleErrors | err) (Maybe colType)
maxOfWhere whereRec _ = do
  { postgresConnection } <- Om.ask
  maybeRow <- PG.queryOne (PG.SQL sql) values postgresConnection # liftAff
  traverse (\row -> parseRow row :: Om.Om _ _ { result :: colType }) maybeRow
    <#> map _.result
  where
  whereResult = whereClauseFragments (Proxy :: Proxy whereRL) whereRec 1
  sql = "SELECT MAX(" <> reflectSymbol (Proxy :: Proxy col)
    <> ") AS result FROM " <> reflectSymbol (Proxy :: Proxy name)
    <> " WHERE " <> intercalate " AND " whereResult.sql
    <> " HAVING MAX(" <> reflectSymbol (Proxy :: Proxy col) <> ") IS NOT NULL"
  values = whereResult.values

-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
-- Distinct
-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

findDistinct
  :: forall @col name cols colEntry rest colType r err
   . IsSymbol name
  => IsSymbol col
  => Row.Cons col colEntry rest cols
  => ExtractType colEntry colType
  => ReadForeign colType
  => Proxy (Table name cols)
  -> Om.Om { postgresConnection :: PG.Connection | r } (parseError :: MultipleErrors | err) (Array colType)
findDistinct _ = do
  { postgresConnection } <- Om.ask
  result <- PG.query (PG.SQL sql) [] postgresConnection # liftAff
  traverse (\row -> parseRow row :: Om.Om _ _ { result :: colType }) result.rows
    <#> map _.result
  where
  colName = reflectSymbol (Proxy :: Proxy col)
  sql = "SELECT DISTINCT " <> colName <> " AS result FROM " <> reflectSymbol (Proxy :: Proxy name)
    <> " ORDER BY result"

findDistinctWhere
  :: forall @col name cols colEntry rest colType whereRow whereRL r err
   . IsSymbol name
  => IsSymbol col
  => Row.Cons col colEntry rest cols
  => ExtractType colEntry colType
  => ReadForeign colType
  => RowToList whereRow whereRL
  => ValidateWhereColumnsRL whereRL cols
  => WhereClauseRL whereRL whereRow
  => { | whereRow }
  -> Proxy (Table name cols)
  -> Om.Om { postgresConnection :: PG.Connection | r } (parseError :: MultipleErrors | err) (Array colType)
findDistinctWhere whereRec _ = do
  { postgresConnection } <- Om.ask
  result <- PG.query (PG.SQL sql) values postgresConnection # liftAff
  traverse (\row -> parseRow row :: Om.Om _ _ { result :: colType }) result.rows
    <#> map _.result
  where
  colName = reflectSymbol (Proxy :: Proxy col)
  whereResult = whereClauseFragments (Proxy :: Proxy whereRL) whereRec 1
  sql = "SELECT DISTINCT " <> colName <> " AS result FROM " <> reflectSymbol (Proxy :: Proxy name)
    <> " WHERE " <> intercalate " AND " whereResult.sql
    <> " ORDER BY result"
  values = whereResult.values

-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
-- Delete with returning
-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

deleteWhereReturning
  :: forall name cols row whereRow whereRL r err
   . IsSymbol name
  => TableRow (Table name cols) row
  => RowToList whereRow whereRL
  => ValidateWhereColumnsRL whereRL cols
  => WhereClauseRL whereRL whereRow
  => ReadForeign { | row }
  => { | whereRow }
  -> Proxy (Table name cols)
  -> Om.Om { postgresConnection :: PG.Connection | r } (parseError :: MultipleErrors | err) (Array { | row })
deleteWhereReturning whereRec _ = do
  { postgresConnection } <- Om.ask
  result <- PG.query (PG.SQL sql) values postgresConnection # liftAff
  traverse parseRow result.rows
  where
  whereResult = whereClauseFragments (Proxy :: Proxy whereRL) whereRec 1
  sql = "DELETE FROM " <> reflectSymbol (Proxy :: Proxy name)
    <> " WHERE " <> intercalate " AND " whereResult.sql
    <> " RETURNING *"
  values = whereResult.values


-- Transaction
-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━



-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
-- Internal
-- ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

parseRow :: forall a ctx err. ReadForeign a => Foreign -> Om.Om ctx (parseError :: MultipleErrors | err) a
parseRow row = case (JSON.read row :: Either _ a) of
  Left errors -> Om.throw { parseError: errors }
  Right parsed -> pure parsed
