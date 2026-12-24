-- | Static missing-definition and transaction-opener requirements for early rejection.
module Occam.Certificate.MissingDef (
    buildMissingDefReqs,
    nativeMissingRelationRequirements,
    nativeSqliteTransactionRequirements,
) where

import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.IntSet (IntSet)
import Data.IntSet qualified as IntSet
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Occam.Certificate.PrefixCache (MissingSymbol (..))
import Occam.Core.Schema (
    DataWrite (..),
    Ident (..),
    Name (..),
    NameRef (..),
    ReadFact (..),
    ReadMode (..),
    RenameOp (..),
    SequenceDef (..),
    TableDef (..),
    ViewDef (..),
 )
import Occam.Core.Semantics (
    BarrierReason (..),
    BarrierScope (..),
    CatalogOp (..),
    ScopedBarrier (..),
    SemanticFacts (..),
    TxEffect (..),
 )
import Occam.Core.Types (Statement (..), StatementId (..))
import Occam.Facts (StatementFacts (..), StatementUnit (..))
import Occam.Frontend.OracleProof (CatalogEffect (..))

{- | For each recognized table use, collect all earlier statements that could
make its table available. The caller still needs native evidence that the
table is absent when this statement runs in a fresh catalog with none of
those predecessors. The other recognized statements preserve its binding.
-}
nativeMissingRelationRequirements ::
    [(Int, CatalogEffect)] -> IntMap (MissingSymbol, IntSet)
nativeMissingRelationRequirements = finish . foldl' step (Map.empty, IntSet.empty, IntMap.empty)
    where
        finish (_, _, requirements) = requirements
        step (!creators, !opaque, !requirements) (sid, effect) =
            case effect of
                CreatesTable table -> (Map.insertWith IntSet.union table (IntSet.singleton sid) creators, opaque, requirements)
                InsertsIntoTable table -> record table
                ReadsTable table -> record table
                UnknownCatalogEffect -> (creators, IntSet.insert sid opaque, requirements)
                ReadsConstant -> (creators, opaque, requirements)
            where
                record table =
                    let possible = IntSet.union opaque (Map.findWithDefault IntSet.empty table creators)
                        updated
                            | IntSet.null possible = requirements
                            | otherwise = IntMap.insert sid (MissingRelation table, possible) requirements
                     in (creators, opaque, updated)

{- | SQLite starts outside a transaction, with no savepoints. Only BEGIN and
SAVEPOINT can leave a user transaction open. Other recognized transaction
commands and ordinary non-result DDL/DML cannot create an opener. Pin all
other predecessors deleted and require the corresponding native diagnostic.
-}
nativeSqliteTransactionRequirements :: [StatementUnit] -> IntMap (MissingSymbol, IntSet)
nativeSqliteTransactionRequirements = finish . foldl' step ((IntSet.empty, Map.empty), IntSet.empty, IntMap.empty)
    where
        finish (_, _, requirements) = requirements
        step (!openers, !opaque, !requirements) unit
            | unitCannotProduceResult unit
            , Just facts <- unitFacts unit =
                let (transactions, savepoints) = openers
                    sem = factSemantics facts
                    effects = factPreTx sem ++ factPostTx sem
                    update acc effect = case transactionDiagnostic effect of
                        Just diagnostic
                            | Just possible <- txRequirement effect transactions savepoints opaque ->
                                IntMap.insert sid (diagnostic, possible) acc
                        _ -> acc
                 in (foldl' (recordTxOpener sid) openers effects, opaque, foldl' update requirements effects)
            | otherwise = (openers, IntSet.insert sid opaque, requirements)
            where
                sid = unStatementId (stmtId (unitStatement unit))

        transactionDiagnostic = \case
            TxCommit _ -> Just InactiveTransaction
            TxRollbackAll -> Just InactiveTransaction
            TxRollbackTo name -> Just (MissingSavepoint (T.toLower (identText name)))
            TxReleaseSavepoint name -> Just (MissingSavepoint (T.toLower (identText name)))
            _ -> Nothing

data MissingDefAcc = MissingDefAcc
    { mdaRelDefs :: !(Map Text IntSet)
    , mdaTxOpens :: !IntSet
    , mdaSpOpens :: !(Map Text IntSet)
    , mdaOpaqueDdl :: !IntSet
    , mdaOpaqueTx :: !IntSet
    , mdaReqs :: !(IntMap [IntSet])
    }

-- | Precompute per-statement required prior definers/openers in source order.
buildMissingDefReqs :: [StatementUnit] -> IntMap [IntSet]
buildMissingDefReqs =
    mdaReqs . foldl' stepMissingDefUnit emptyAcc
    where
        emptyAcc = MissingDefAcc Map.empty IntSet.empty Map.empty IntSet.empty IntSet.empty IntMap.empty

stepMissingDefUnit :: MissingDefAcc -> StatementUnit -> MissingDefAcc
stepMissingDefUnit acc unit = case unitFacts unit of
    Nothing ->
        acc
            { mdaOpaqueDdl = IntSet.insert sid (mdaOpaqueDdl acc)
            , mdaOpaqueTx = IntSet.insert sid (mdaOpaqueTx acc)
            }
    Just facts -> stepMissingDefFacts sid acc facts
    where
        !sid = unStatementId (stmtId (unitStatement unit))

stepMissingDefFacts :: Int -> MissingDefAcc -> StatementFacts -> MissingDefAcc
stepMissingDefFacts sid acc facts =
    MissingDefAcc
        { mdaRelDefs = relDefs'
        , mdaTxOpens = txOpens'
        , mdaSpOpens = spOpens'
        , mdaOpaqueDdl =
            if any isOpaqueDdlBarrier barriers then IntSet.insert sid (mdaOpaqueDdl acc) else mdaOpaqueDdl acc
        , mdaOpaqueTx =
            if any isOpaqueTxBarrier barriers then IntSet.insert sid (mdaOpaqueTx acc) else mdaOpaqueTx acc
        , mdaReqs = if null allReqs then mdaReqs acc else IntMap.insert sid allReqs (mdaReqs acc)
        }
    where
        sem = factSemantics facts
        ops = factOps sem
        barriers = factBarriers sem
        txs = factPreTx sem ++ factPostTx sem
        -- Never require referenced relations inside deferred view/trigger DDL or DROP.
        skipRelReqs = any isDeferredOrDropOp ops
        selfDefined = Set.fromList (concatMap opDefinedRelNames ops)
        refRels
            | skipRelReqs = []
            | otherwise =
                Set.toList (Set.fromList (concatMap opReferencedRelNames ops) `Set.difference` selfDefined)
        relReqs =
            [ IntSet.union defs (mdaOpaqueDdl acc)
            | rel <- refRels
            , Just defs <- [Map.lookup rel (mdaRelDefs acc)]
            ]
        txReqs =
            [ req
            | tx <- txs
            , Just req <- [txRequirement tx (mdaTxOpens acc) (mdaSpOpens acc) (mdaOpaqueTx acc)]
            ]
        allReqs = dedupIntSetsSmall (relReqs ++ txReqs)
        relDefs' =
            foldl'
                (\m rel -> Map.insertWith IntSet.union rel (IntSet.singleton sid) m)
                (mdaRelDefs acc)
                (Set.toList selfDefined)
        (txOpens', spOpens') = foldl' (recordTxOpener sid) (mdaTxOpens acc, mdaSpOpens acc) txs

isDeferredOrDropOp :: CatalogOp -> Bool
isDeferredOrDropOp = \case
    DefineTableOp _ -> True
    DefineViewOp _ -> True
    DefineTriggerOp _ -> True
    DefineIndexOp _ -> True
    DefineTypeOp _ -> True
    DefineDomainOp _ -> True
    DefineStatisticsOp _ -> True
    DropCatalogOp _ -> True
    AlterTableOp _ -> True
    AlterTypeOp _ -> True
    AlterDomainOp _ -> True
    AlterStatisticsOp _ -> True
    _ -> False

baseRelName :: Name -> Text
baseRelName (Name []) = T.empty
baseRelName (Name parts) = T.toLower (identText (lastPart parts))
    where
        lastPart [x] = x
        lastPart (_ : xs) = lastPart xs
        lastPart [] = Ident T.empty

opDefinedRelNames :: CatalogOp -> [Text]
opDefinedRelNames = \case
    DefineTableOp td -> [baseRelName (tableName td)]
    DefineViewOp vd -> [baseRelName (viewName vd)]
    DefineSequenceOp sd -> [baseRelName (sequenceName sd)]
    RenameOp _ (RenameRelation _ newName _) -> [baseRelName newName]
    RenameOp _ (RenamePermanentRelation _ newName _) -> [baseRelName newName]
    _ -> []

opReferencedRelNames :: CatalogOp -> [Text]
opReferencedRelNames = \case
    ReadOp rf
        | readMode rf /= ReadSchema -> [baseRelName (nameRefName (readSource rf))]
    PurgeMariaDBHistoryOp target cutoffReads ->
        baseRelName (nameRefName target)
            : [baseRelName (nameRefName (readSource rf)) | rf <- cutoffReads, readMode rf /= ReadSchema]
    WriteDataOp dw ->
        baseRelName (nameRefName (dataWriteTarget dw))
            : [baseRelName (nameRefName (readSource rf)) | rf <- dataWriteReads dw, readMode rf /= ReadSchema]
    _ -> []

txRequirement :: TxEffect -> IntSet -> Map Text IntSet -> IntSet -> Maybe IntSet
txRequirement tx txOpens spOpens opaqueTx = case tx of
    TxCommit _
        | not (IntSet.null txOpens) -> Just (IntSet.union txOpens opaqueTx)
    TxRollbackAll
        | not (IntSet.null txOpens) -> Just (IntSet.union txOpens opaqueTx)
    TxRollbackTo sp ->
        IntSet.union opaqueTx <$> Map.lookup (T.toLower (identText sp)) spOpens
    TxReleaseSavepoint sp ->
        IntSet.union opaqueTx <$> Map.lookup (T.toLower (identText sp)) spOpens
    _ -> Nothing

recordTxOpener :: Int -> (IntSet, Map Text IntSet) -> TxEffect -> (IntSet, Map Text IntSet)
recordTxOpener sid (txOpens, spOpens) = \case
    TxBegin _ -> (IntSet.insert sid txOpens, spOpens)
    TxSavepoint sp ->
        let spKey = T.toLower (identText sp)
         in (IntSet.insert sid txOpens, Map.insertWith IntSet.union spKey (IntSet.singleton sid) spOpens)
    _ -> (txOpens, spOpens)

isOpaqueDdlBarrier :: ScopedBarrier -> Bool
isOpaqueDdlBarrier sb =
    case barrierScope sb of
        UserVariableScope _ -> False
        AnyUserVariableScope -> False
        SessionConfigKeyScope _ -> False
        GlobalScope -> True
        _ -> case barrierReason sb of
            SyntaxErrorBarrier -> True
            UnknownStatementBarrier -> True
            UnknownRelationBarrier -> True
            UnknownDDLBarrier -> True
            UnknownDMLBarrier -> True
            UnknownAlterBarrier -> True
            UnknownViewBarrier -> True
            UnknownSessionEffectBarrier -> True
            SQLiteExecutionModeBarrier -> True
            UnsupportedTriggerBodyBarrier -> True
            OpaqueTriggerBodyBarrier -> True
            _ -> False

isOpaqueTxBarrier :: ScopedBarrier -> Bool
isOpaqueTxBarrier sb =
    case barrierScope sb of
        UserVariableScope _ -> False
        AnyUserVariableScope -> False
        SessionConfigKeyScope _ -> False
        _ -> case barrierReason sb of
            SyntaxErrorBarrier -> True
            UnknownStatementBarrier -> True
            UnknownSessionEffectBarrier -> True
            SQLiteExecutionModeBarrier -> True
            UnsupportedTransactionBarrier -> True
            _ -> False

dedupIntSetsSmall :: [IntSet] -> [IntSet]
dedupIntSetsSmall [] = []
dedupIntSetsSmall (x : xs) = x : dedupIntSetsSmall (filter (/= x) xs)
