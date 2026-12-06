{- | Small SQL inputs shared by the frontend layers. Expectations stay in each
layer's tests so a parser failure is not mistaken for an oracle failure.
-}
module JoinContractFixtures (
    chainSetup,
    chainQuery,
    filteringSetup,
    filteringWithUnrelatedWrite,
    filteringQuery,
    groupedSetup,
    groupedQuery,
    generatorOrdinalQuery,
    script,
) where

import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as BSC

chainSetup :: [ByteString]
chainSetup =
    [ "CREATE TABLE a(id INT, k INT);"
    , "INSERT INTO a VALUES (1,8);"
    , "CREATE TABLE b(id INT, payload INT);"
    , "INSERT INTO b VALUES (1,10);"
    , "CREATE TABLE c(z INT);"
    , "INSERT INTO c VALUES (0);"
    , "UPDATE c SET z=8;"
    ]

chainQuery :: ByteString -> ByteString
chainQuery joinPrefix =
    "SELECT * FROM a " <> joinPrefix <> " b SEMI JOIN c ON a.k=c.z;"

filteringSetup :: [ByteString]
filteringSetup =
    [ "CREATE TABLE a(id INT, a_value INT);"
    , "INSERT INTO a VALUES (1,10),(1,11),(2,20),(NULL,9);"
    , "CREATE TABLE b(id INT, b_value INT);"
    , "INSERT INTO b VALUES (0,30),(0,31),(NULL,32);"
    , "UPDATE b SET id=1 WHERE id=0;"
    ]

-- Leave the setup-only version available for testing schema-column removal:
-- a column mentioned by this harmless UPDATE is nevertheless in use there.
filteringWithUnrelatedWrite :: [ByteString]
filteringWithUnrelatedWrite = filteringSetup ++ ["UPDATE b SET b_value=99 WHERE id IS NULL;"]

filteringQuery :: ByteString -> ByteString
filteringQuery kind =
    "SELECT * FROM a " <> kind <> " JOIN b USING (\"id\") ORDER BY a_value;"

groupedSetup :: [ByteString]
groupedSetup =
    [ "CREATE TABLE a(id INT);"
    , "INSERT INTO a VALUES (1),(2);"
    , "CREATE TABLE b(k INT, inner_key INT);"
    , "INSERT INTO b VALUES (3,7);"
    , "CREATE TABLE c(inner_key INT);"
    , "INSERT INTO c VALUES (7);"
    , "UPDATE b SET k=2 WHERE inner_key=7;"
    ]

groupedQuery :: ByteString
groupedQuery =
    "SELECT a.id FROM a SEMI JOIN (b INNER JOIN c ON b.inner_key=c.inner_key) g ON a.id=g.k;"

-- | Removing the first CTE column changes which value ORDER BY 2 sorts.
generatorOrdinalQuery :: ByteString -> Bool -> ByteString
generatorOrdinalQuery joinKind keepPad =
    "WITH r("
        <> names
        <> ") AS (SELECT "
        <> columns
        <> " FROM numbers(2) ORDER BY 2) "
        <> "SELECT l.number,r.z FROM numbers(2) l "
        <> joinKind
        <> " JOIN r "
        <> "ORDER BY l.number SETTINGS max_threads=1;"
    where
        names = if keepPad then "pad,z,k" else "z,k"
        columns = (if keepPad then "number AS pad," else "") <> "number+21 AS z,2-number AS k"

script :: [ByteString] -> ByteString -> ByteString
script setup query = BSC.unlines (setup ++ [query])
