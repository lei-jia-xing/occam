{-# LANGUAGE OverloadedStrings #-}

-- | DuckDB statement execution engine with query timeout interrupts and trace emission.
module Occam.Oracle.DuckDB.Execution (
    ExecutionResult,
    ObserveResult,
    StatementFailure,
    executeDuckDBResult,
    executeDuckDBResultWithFootprints,
    executeDuckDBResultWith,
    executeDuckDBResultWithReplay,
    executeWithAPI,
    ignoreStatementFailure,
) where

import Control.Concurrent (
    forkIO,
    forkIOWithUnmask,
    killThread,
    newEmptyMVar,
    putMVar,
    readMVar,
    threadDelay,
    tryReadMVar,
 )
import Control.Exception qualified as Exception
import Control.Exception.Safe (SomeException, bracket, displayException, try)
import Control.Monad (forM, forM_, when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Cont (ContT (..), evalContT)
import Data.Aeson (FromJSON (..), Value (..), eitherDecodeStrict', withObject, (.:), (.:?))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BSC
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.IntMap.Strict qualified as IntMap
import Data.IntSet qualified as IntSet
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Foreign.C.String (CString, peekCString, withCString)
import Foreign.C.Types (CInt (..))
import Foreign.Marshal.Alloc (alloca, allocaBytes, callocBytes, free)
import Foreign.Marshal.Utils (fillBytes)
import Foreign.Ptr (Ptr, nullPtr)
import Foreign.Storable (peek)
import Occam.Core (
    Ident (..),
    Name (..),
    NameRef (..),
    RelationFootprint (..),
    ResultTrace (..),
    Span (..),
    Statement (..),
 )
import Occam.Frontend.OracleProof (CatalogEffect (ReadsConstant), catalogEffects)
import Occam.Oracle.DuckDB.FFI (
    DuckDBAPI (..),
    DuckDBError (..),
    DuckDBResult,
    DuckdbConnection,
    DuckdbDatabase,
    DuckdbExtractedStatements,
    DuckdbPreparedStatement,
    IdxT,
    closeDatabase,
    duckdbErrorText,
    getDuckDBAPI,
    openFreshDatabase,
    resultKind,
    resultSize,
 )
import Occam.Oracle.DuckDB.Result (observeRows)
import Occam.Oracle.Result (ResultSet (..))
import Occam.Parser (
    ParsedSQL (..),
    SQLDialect (DuckDB),
    StatementUnit (..),
    parseSQL,
    spanOnlyOptions,
 )
import System.Timeout (timeout)

-- | Callback computing a typed result observation directly from a native @duckdb_result@.
type ObserveResult a = DuckDBAPI -> Ptr DuckDBResult -> IO (Either DuckDBError a)

-- | Result of a timed DuckDB execution: an observed value paired with its 'ResultTrace' when a result set was produced.
type ExecutionResult a = Either DuckDBError (Maybe (a, ResultTrace))

-- | Hook invoked when a prefix or statement fails; receives total statement count, failing ordinal, native prefix check, and error text.
type StatementFailure = Int -> Int -> (ByteString -> IO Bool) -> Text -> IO ()

-- | Default no-op 'StatementFailure' callback.
ignoreStatementFailure :: StatementFailure
ignoreStatementFailure _ _ _ _ = pure ()

-- | Execute SQL against a fresh in-memory DuckDB database and decode the final 'ResultSet' and 'ResultTrace'.
executeDuckDBResult ::
    Int -> ByteString -> IO (Either DuckDBError (Maybe (ResultSet, ResultTrace)))
executeDuckDBResult = executeDuckDBResultWith observeRows

-- | Gather physical-plan relation accesses on the preflight connection.
executeDuckDBResultWithFootprints ::
    ObserveResult Bool -> Int -> ByteString -> IO (ExecutionResult ResultSet)
executeDuckDBResultWithFootprints matchesExpected micros sql
    | BS.elem 0 sql = pure (Left (DuckDBExecutionError "SQL contains a NUL byte"))
    | otherwise = do
        loaded <- getDuckDBAPI
        case loaded of
            Left err -> pure (Left err)
            Right api -> do
                units <- parseSQL (spanOnlyOptions DuckDB) sql
                let statements = either (const []) (map unitStatement . parsedUnits) units
                executeWithPlanCapture
                    statements
                    (Just matchesExpected)
                    api
                    observeRows
                    Nothing
                    ignoreStatementFailure
                    micros
                    sql

-- | Execute SQL on a fresh in-memory DuckDB instance using a custom result observer.
executeDuckDBResultWith :: ObserveResult a -> Int -> ByteString -> IO (ExecutionResult a)
executeDuckDBResultWith observe =
    executeDuckDBResultWithReplay observe Nothing ignoreStatementFailure

-- | Execute SQL using an optional checkpoint database and failing-statement callback under a microsecond timeout.
executeDuckDBResultWithReplay ::
    ObserveResult a ->
    Maybe (Bool, DuckdbDatabase) ->
    StatementFailure ->
    Int ->
    ByteString ->
    IO (ExecutionResult a)
executeDuckDBResultWithReplay observe db onFailure micros sql
    | BS.elem 0 sql = pure (Left (DuckDBExecutionError "SQL contains a NUL byte"))
    | otherwise = do
        mApi <- getDuckDBAPI
        case mApi of
            Left err -> pure (Left err)
            Right api -> executeWithAPI api observe db onFailure micros sql

-- | Execute SQL given an already-loaded 'DuckDBAPI' dispatch table.
executeWithAPI ::
    DuckDBAPI ->
    ObserveResult a ->
    Maybe (Bool, DuckdbDatabase) ->
    StatementFailure ->
    Int ->
    ByteString ->
    IO (ExecutionResult a)
executeWithAPI = executeWithPlanCapture [] Nothing

executeWithPlanCapture ::
    [Statement] ->
    Maybe (ObserveResult Bool) ->
    DuckDBAPI ->
    ObserveResult a ->
    Maybe (Bool, DuckdbDatabase) ->
    StatementFailure ->
    Int ->
    ByteString ->
    IO (ExecutionResult a)
executeWithPlanCapture statements matchesExpected api observe existing onFailure micros sql = do
    res <- try $ case existing of
        Just (configureDb, db) -> runOnDb configureDb db
        Nothing -> bracket (openFreshDatabase api) (closeDatabase api) (runOnDb True)
    pure $ case res of
        Left (err :: SomeException) -> Left (DuckDBInfrastructureError (T.pack (displayException err)))
        Right inner -> inner
    where
        connectDb db conPtr = do
            st <- apiConnect api db conPtr
            if st /= 0
                then fail "Failed to connect to in-memory DuckDB database"
                else peek conPtr
        runOnDb configureDb db = evalContT do
            conPtr <- ContT alloca
            con <- ContT $ bracket (connectDb db conPtr) (\_ -> apiDisconnect api conPtr)
            liftIO do
                mRes <- executeInterruptibly micros (apiInterrupt api con) do
                    let needsConfigure = configureDb && isNothing (apiConfigOpen api)
                    when needsConfigure (configureDuckDBConnection api con)
                    runDuckDBStatements statements matchesExpected api observe onFailure con sql
                pure (fromMaybe (Left DuckDBTimeout) mRes)

withExtractedStatements ::
    DuckDBAPI ->
    DuckdbConnection ->
    ByteString ->
    (IdxT -> DuckdbExtractedStatements -> CString -> IO b) ->
    IO b
withExtractedStatements api con bytes use = evalContT do
    sqlCStr <- ContT $ BSC.useAsCString bytes
    extPtr <- ContT alloca
    (n, ext) <- ContT $ bracket (extractOnce sqlCStr extPtr) (\_ -> apiDestroyExtracted api extPtr)
    liftIO do
        cErr <- apiExtractStatementsError api ext
        use n ext cErr
    where
        extractOnce sqlCStr extPtr = do
            num <- apiExtractStatements api con sqlCStr extPtr
            extracted <- peek extPtr
            pure (num, extracted)

runDuckDBStatements ::
    [Statement] ->
    Maybe (ObserveResult Bool) ->
    DuckDBAPI ->
    ObserveResult a ->
    StatementFailure ->
    DuckdbConnection ->
    ByteString ->
    IO (ExecutionResult a)
runDuckDBStatements statements matchesExpected api observe onFailure con sql =
    withExtractedStatements api con sql $ \n ext cErr ->
        if cErr /= nullPtr
            then Left . DuckDBExecutionError . T.pack <$> peekCString cErr
            else do
                let execute collect observePrior = case n of
                        0 -> pure (Right Nothing)
                        1 -> collect 0 >> executeSingleExtracted api observe onFailure con ext
                        _ -> executeManyExtracted api observe onFailure collect observePrior con ext n
                planCapture <-
                    if n > 0 && not (null statements) && fromIntegral n == length statements
                        then and <$> forM statements (verifyStatementBoundary api con 1 . stmtRaw)
                        else pure False
                if not planCapture
                    then execute (const (pure ())) (\_ _ -> pure ())
                    else do
                        footprints <- newIORef IntMap.empty
                        prefixVerdicts <- newIORef IntMap.empty
                        let byOrdinal = IntMap.fromDistinctAscList (zip [0 ..] statements)
                            constantProbe =
                                matchesExpected >>= \match ->
                                    if all constant (catalogEffects DuckDB sql statements) then Just match else Nothing
                            constant (_, ReadsConstant) = True
                            constant _ = False
                            collect ordinal = forM_ (IntMap.lookup (fromIntegral ordinal) byOrdinal) $ \stmt -> do
                                observed <- observePlan api con (stmtRaw stmt)
                                forM_ observed $ \footprint ->
                                    modifyIORef' footprints (IntMap.insert (fromIntegral ordinal) footprint)
                            observePrior ordinal ptr = forM_ constantProbe $ \match -> do
                                verdict <- match api ptr
                                forM_ verdict $ \same ->
                                    modifyIORef' prefixVerdicts (IntMap.insert (fromIntegral ordinal) same)
                        outcome <- execute collect observePrior
                        accesses <- readIORef footprints
                        earlier <- readIORef prefixVerdicts
                        let attach (rows, trace) =
                                let
                                    -- The caller verifies the final result against the baseline.
                                    verdicts = IntMap.insert (traceLastResultIndex trace) True earlier
                                    complete =
                                        isJust constantProbe
                                            && IntMap.size verdicts == traceStatementCount trace
                                            && IntMap.keysSet verdicts == traceResultIndices trace
                                 in
                                    ( rows
                                    , trace
                                        { traceRelationFootprints = accesses
                                        , traceEndByteOffsets = Just (map (spanEndByte . stmtSpan) statements)
                                        , traceDeterministic = complete
                                        , tracePrefixMatchIndices =
                                            if complete then IntMap.keysSet (IntMap.filter id verdicts) else IntSet.empty
                                        }
                                    )
                        pure (fmap (fmap attach) outcome)

-- NOTE: In-memory connections can otherwise read or modify external files.
configureDuckDBConnection :: DuckDBAPI -> DuckdbConnection -> IO ()
configureDuckDBConnection api con = evalContT do
    settings <- ContT $ withCString "SET enable_external_access = false; SET lock_configuration = true;"
    status <- ContT $ \use -> withDuckDBResult api (apiQuery api con settings) (\s _ -> use s)
    liftIO $ when (status /= 0) (fail "Could not disable and lock DuckDB external access")

withDuckDBResult ::
    DuckDBAPI -> (Ptr DuckDBResult -> IO CInt) -> (CInt -> Ptr DuckDBResult -> IO a) -> IO a
withDuckDBResult api execute use = do
    size <- resultSize
    evalContT do
        ptr <- ContT $ allocaBytes (fromIntegral size)
        status <- ContT $ bracket (execute ptr) (const (apiDestroyResult api ptr))
        liftIO $ use status ptr

prepareAndExecuteStatement ::
    DuckDBAPI ->
    DuckdbConnection ->
    DuckdbExtractedStatements ->
    IdxT ->
    Ptr DuckdbPreparedStatement ->
    Ptr DuckDBResult ->
    IO (Either DuckDBError CInt)
prepareAndExecuteStatement api con ext idx prepPtr buf =
    bracket
        (apiPrepareExtractedStatement api con ext idx prepPtr)
        (const (apiDestroyPrepare api prepPtr))
        $ \status -> do
            prep <- peek prepPtr
            if status /= 0
                then Left . DuckDBExecutionError <$> duckdbErrorText "Prepare error" (apiPrepareError api prep)
                else do
                    execStatus <- apiExecutePrepared api prep buf
                    if execStatus /= 0
                        then Left . DuckDBExecutionError <$> duckdbErrorText "Execution error" (apiResultError api buf)
                        else Right <$> resultKind (apiResultKind api) buf

executeSingleExtracted ::
    DuckDBAPI ->
    ObserveResult a ->
    StatementFailure ->
    DuckdbConnection ->
    DuckdbExtractedStatements ->
    IO (ExecutionResult a)
executeSingleExtracted api observe onFailure con ext = evalContT do
    prepPtr <- ContT alloca
    size <- liftIO $ fromIntegral <$> resultSize
    current <- ContT $ bracket (callocBytes size) (\ptr -> apiDestroyResult api ptr >> free ptr)
    liftIO do
        executed <- prepareAndExecuteStatement api con ext 0 prepPtr current
        case executed of
            Left err@(DuckDBExecutionError message) -> do
                onFailure 1 0 (verifyStatementBoundary api con 1) message
                pure (Left err)
            Left err -> pure (Left err)
            Right 3 ->
                observeRetainedResult api observe current 1 (Just 0) (Just 0) (IntSet.singleton 0)
            Right _ -> pure (Right Nothing)

executeManyExtracted ::
    DuckDBAPI ->
    ObserveResult a ->
    StatementFailure ->
    (IdxT -> IO ()) ->
    (IdxT -> Ptr DuckDBResult -> IO ()) ->
    DuckdbConnection ->
    DuckdbExtractedStatements ->
    IdxT ->
    IO (ExecutionResult a)
executeManyExtracted api observe onFailure collect observePrior con ext n = evalContT do
    prepPtr <- ContT alloca
    size <- liftIO $ fromIntegral <$> resultSize
    let withBuffer = bracket (callocBytes size) (\ptr -> apiDestroyResult api ptr >> free ptr)
        clear ptr = Exception.mask_ (apiDestroyResult api ptr >> fillBytes ptr 0 size)
    -- The buffers own the latest query result and the current execution.
    current0 <- ContT withBuffer
    retained0 <- ContT withBuffer
    liftIO $ loop clear prepPtr 0 current0 retained0 Nothing Nothing IntSet.empty
    where
        loop _ _ i _ retained firstResult lastResult resultIndices
            | i >= n = observeRetainedResult api observe retained n firstResult lastResult resultIndices
        loop clear prepPtr i current retained firstResult lastResult resultIndices = do
            collect i
            executed <- prepareAndExecuteStatement api con ext i prepPtr current
            case executed of
                Left err@(DuckDBExecutionError message) -> do
                    onFailure (fromIntegral n) (fromIntegral i) (verifyStatementBoundary api con (i + 1)) message
                    pure (Left err)
                Left err -> pure (Left err)
                Right 3 -> do
                    -- DUCKDB_RESULT_TYPE_QUERY_RESULT
                    forM_ lastResult (`observePrior` retained)
                    clear retained
                    loop
                        clear
                        prepPtr
                        (i + 1)
                        retained
                        current
                        (Just (fromMaybe i firstResult))
                        (Just i)
                        (IntSet.insert (fromIntegral i) resultIndices)
                Right _ -> do
                    clear current
                    loop clear prepPtr (i + 1) current retained firstResult lastResult resultIndices

verifyStatementBoundary :: DuckDBAPI -> DuckdbConnection -> IdxT -> ByteString -> IO Bool
verifyStatementBoundary api con expectedCount prefix =
    withExtractedStatements api con prefix $ \count _ errPtr ->
        pure (count == expectedCount && errPtr == nullPtr)

data PlanNode = PlanNode !Text !(Maybe Text) ![PlanNode]

instance FromJSON PlanNode where
    parseJSON = withObject "DuckDB physical operator" $ \node -> do
        name <- node .: "name"
        children <- node .: "children"
        detail <- node .: "extra_info"
        table <- withObject "DuckDB operator detail" (.:? "Table") detail
        pure (PlanNode name table children)

observePlan :: DuckDBAPI -> DuckdbConnection -> ByteString -> IO (Maybe RelationFootprint)
observePlan api con bytes
    | keyword `notElem` ["SELECT", "WITH", "INSERT", "UPDATE", "DELETE"] = pure Nothing
    | otherwise = BSC.useAsCString ("EXPLAIN (FORMAT JSON) " <> bytes) $ \command ->
        withDuckDBResult api (apiQuery api con command) $ \status ptr ->
            if status /= 0
                then pure Nothing
                else do
                    result <- observeRows api ptr
                    pure $ do
                        rows <- either (const Nothing) (Just . resultRows) result
                        json <- lookup "physical_plan" [(key, val) | [String key, String val] <- rows]
                        plan <- either (const Nothing) Just (eitherDecodeStrict' (TE.encodeUtf8 json))
                        pure (planFootprint plan)
    where
        keyword = BSC.map upper (BSC.takeWhile isLetter (BSC.dropWhile (`elem` (" \t\r\n" :: String)) bytes))
        isLetter char = isAsciiUpper char || isAsciiLower char
        upper char | isAsciiLower char = toEnum (fromEnum char - 32)
        upper char = char

planFootprint :: [PlanNode] -> RelationFootprint
planFootprint plan = RelationFootprint relationsRead writes opaque
    where
        (nodes, tables) = unzip (concatMap flattenPlan plan)
        flattenPlan (PlanNode name table children) = (T.strip name, table) : concatMap flattenPlan children
        relationsRead = Set.fromList [ref | Just table <- tables, Just ref <- [planTable table]]
        -- UPDATE and DELETE name their target through the physical table scan.
        -- An INSERT target is absent from DuckDB's physical plan.
        singleTarget = Set.size relationsRead == 1 && any (`elem` ["UPDATE", "DELETE"]) nodes
        writes = if singleTarget then relationsRead else Set.empty
        opaque = any unmodeled (zip nodes tables) || (any (`elem` ["UPDATE", "DELETE"]) nodes && not singleTarget)
        unmodeled (name, table)
            | name `elem` ["SEQ_SCAN", "TABLE_SCAN", "INDEX_SCAN"] = isNothing (table >>= planTable)
            | otherwise =
                name
                    `notElem` [ "PROJECTION"
                              , "FILTER"
                              , "HASH_JOIN"
                              , "CROSS_PRODUCT"
                              , "NESTED_LOOP_JOIN"
                              , "UNGROUPED_AGGREGATE"
                              , "HASH_GROUP_BY"
                              , "ORDER_BY"
                              , "TOP_N"
                              , "LIMIT"
                              , "STREAMING_LIMIT"
                              , "UNION"
                              , "DUMMY_SCAN"
                              , "EMPTY_RESULT"
                              , "UPDATE"
                              , "DELETE"
                              ]
        planTable table = case T.splitOn "." table of
            [catalog, schema, relation]
                | all plainName [catalog, schema, relation] ->
                    Just (NameRef (Name (map (Ident . T.toLower) [catalog, schema, relation])) (catalog == "temp"))
            _ -> Nothing
        plainName name = not (T.null name) && T.all (\c -> isAsciiLower c || isAsciiUpper c || isDigit c || c == '_') name

observeRetainedResult ::
    DuckDBAPI ->
    ObserveResult a ->
    Ptr DuckDBResult ->
    IdxT ->
    Maybe IdxT ->
    Maybe IdxT ->
    IntSet.IntSet ->
    IO (ExecutionResult a)
observeRetainedResult _ _ _ _ _ Nothing _ = pure (Right Nothing)
observeRetainedResult api observe retained n firstResult (Just index) resultIndices = do
    result <- observe api retained
    let trace =
            ResultTrace
                { traceStatementCount = fromIntegral n
                , traceFirstResultIndex = fromIntegral (fromMaybe index firstResult)
                , traceLastResultIndex = fromIntegral index
                , traceResultIndices = resultIndices
                , tracePrefixMatchIndices = IntSet.empty
                , traceDeterministic = False
                , traceEndByteOffsets = Nothing
                , traceRelationFootprints = IntMap.empty
                }
    pure (fmap (\rows -> Just (rows, trace)) result)

-- NOTE: Native interruption is cooperative. Keep the connection alive until
-- the worker leaves DuckDB, including when the shared budget cancels a probe.
executeInterruptibly :: Int -> IO () -> IO a -> IO (Maybe a)
executeInterruptibly micros interrupt work =
    bracket start terminate $ \(_, done) ->
        timeout micros (readMVar done >>= either Exception.throwIO pure)
    where
        start = do
            done <- newEmptyMVar
            worker <- forkIOWithUnmask $ \unmask ->
                Exception.try @SomeException (unmask work) >>= putMVar done
            pure (worker, done)
        terminate (worker, done) = Exception.uninterruptibleMask_ $ do
            pending <- tryReadMVar done
            case pending of
                Just _ -> pure ()
                Nothing -> do
                    _ <- forkIO (killThread worker)
                    drain done
        drain done = do
            interrupt
            threadDelay 1000
            result <- tryReadMVar done
            case result of
                Nothing -> drain done
                Just _ -> pure ()
