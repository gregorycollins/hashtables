{-# LANGUAGE BangPatterns             #-}
{-# LANGUAGE CPP                      #-}
{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE RankNTypes               #-}

module Data.HashTable.Test.Common
  ( FixedTableType
  , dummyTable
  , forceType
  , tests
  , basicOnlyTests
  ) where

------------------------------------------------------------------------------
#if !MIN_VERSION_base(4,8,0)
import           Control.Applicative                  (pure, (<$>))
#endif
import           Control.Applicative                  ((<|>))
import           Control.Exception                    (ErrorCall (..), try)
import           Control.Monad                        (foldM_, when)
import qualified Control.Monad                        as Monad
import           Data.IORef
import           Data.List                            hiding (delete, insert,
                                                       lookup)
import           Data.Vector                          (Vector)
import qualified Data.Vector                          as V
import qualified Data.Vector.Mutable                  as MV
import           Prelude                              hiding (lookup, mapM_)
import           System.Random.MWC
import           System.Timeout
import           Test.Tasty
import           Test.Tasty.HUnit                     hiding (assert)
import           Test.Tasty.QuickCheck
import qualified Test.QuickCheck                      as QC
import           Test.QuickCheck.Monadic              (PropertyM, assert,
                                                       forAllM, monadicIO, pre,
                                                       run)
------------------------------------------------------------------------------
import           Control.Monad.ST                     (stToIO)
import           Data.Hashable                        (Hashable (..))
import qualified Data.HashTable.Class                 as C
import qualified Data.HashTable.ST.Basic              as Basic
import           Data.HashTable.Internal.Utils        (unsafeIOToST)
import           Data.HashTable.IO

#ifndef PORTABLE
import           Control.Concurrent
import           Foreign                              (Ptr, free, malloc, poke)
import           Foreign.C.Types                      (CInt (..))
#endif

------------------------------------------------------------------------------
type FixedTableType h = forall k v . IOHashTable h k v
type HashTest = forall h . C.HashTable h => String -> FixedTableType h -> TestTree
data SomeTest = SomeTest HashTest


------------------------------------------------------------------------------
announce :: Show a => String -> a -> IO ()
#ifdef DEBUG
announce nm x = do
    putStrLn "\n============================="
    putStrLn $ concat [ "starting "
                      , nm
                      , " with "
                      , show x
                      ]
    putStrLn "============================="
#else
announce _ _ = return ()
#endif


------------------------------------------------------------------------------
announceQ :: Show a => String -> a -> PropertyM IO ()
announceQ nm x = run $ announce nm x


------------------------------------------------------------------------------
assertEq :: (Eq a, Show a) =>
            String -> a -> a -> PropertyM IO ()
assertEq s expected got =
    when (expected /= got) $ do
      fail $ s ++ ": expected '" ++ show expected ++ "', got '"
               ++ show got ++ "'"


------------------------------------------------------------------------------
forceType :: forall m h k1 k2 v1 v2 . (Monad m, C.HashTable h) =>
             IOHashTable h k1 v1 -> IOHashTable h k2 v2 -> m ()
forceType _ _ = return ()


------------------------------------------------------------------------------
dummyTable :: forall k v h . C.HashTable h => IOHashTable h k v
dummyTable = undefined


------------------------------------------------------------------------------
tests :: C.HashTable h => String -> FixedTableType h -> TestTree
tests prefix dummyArg = testGroup prefix $ map f ts
  where
    f (SomeTest ht) = ht prefix dummyArg

    ts = [ SomeTest testFromListToList
         , SomeTest testInsert
         , SomeTest testInsert2
         , SomeTest testNewAndInsert
         , SomeTest testGrowTable
         , SomeTest testDelete
         , SomeTest testNastyFullLookup
         , SomeTest testForwardSearch3
         , SomeTest testMutate
         , SomeTest testMutateGrow
         , SomeTest testMutateIO
         , SomeTest testNewSized
         , SomeTest testFromListWithSizeHint
         , SomeTest testComputeOverhead
         , SomeTest testHashCollisions
         , SomeTest testHashOverflow
         , SomeTest testFoldMapM
         , SomeTest testLookupIndex
         , SomeTest testNextByIndexWalk
         ]


------------------------------------------------------------------------------
testFromListToList :: HashTest
testFromListToList prefix dummyArg =
    testProperty (prefix ++ "/fromListToList") $
                 monadicIO $ do
                     rng <- initializeRNG
                     forAllM arbitrary $ prop rng

  where
    prop :: GenIO -> [(Int, Int)] -> PropertyM IO ()
    prop rng origL = do
        let l = V.toList $ shuffleVector rng $ V.fromList $ dedupe origL
        announceQ "fromListToList" l
        ht <- run $ fromList l
        l' <- run $ toList ht
        assertEq "fromList . toList == id" (sort l) (sort l')
        forceType dummyArg ht


------------------------------------------------------------------------------
testInsert :: HashTest
testInsert prefix dummyArg =
    testProperty (prefix ++ "/insert") $
                 monadicIO $ do
                     rng <- initializeRNG
                     forAllM arbitrary $ prop rng

  where
    prop :: GenIO -> ([(Int, Int)], (Int,Int)) -> PropertyM IO ()
    prop rng o@(origL, (k,v)) = do
        announceQ "insert" o
        let l = V.toList $ shuffleVector rng $ V.fromList $ remove k $ dedupe origL
        assert $ all (\t -> fst t /= k) l

        ht <- run $ fromList l
        nothing <- run $ lookup ht k
        assertEq ("lookup " ++ show k) Nothing nothing

        run $ insert ht k v
        r <- run $ lookup ht k
        assertEq ("lookup2 " ++ show k) (Just v) r

        forceType dummyArg ht


------------------------------------------------------------------------------
testInsert2 :: HashTest
testInsert2 prefix dummyArg =
    testProperty (prefix ++ "/insert2") $
                 monadicIO $ do
                     rng <- initializeRNG
                     forAllM arbitrary $ prop rng

  where
    prop :: GenIO -> ([(Int, Int)], (Int,Int,Int)) -> PropertyM IO ()
    prop rng o@(origL, (k,v,v2)) = do
        announceQ "insert2" o
        let l = V.toList $ shuffleVector rng $ V.fromList $ dedupe origL
        ht   <- run $ fromList l

        run $ insert ht k v
        r <- run $ lookup ht k
        assertEq ("lookup1 " ++ show k) (Just v) r

        run $ insert ht k v2
        r' <- run $ lookup ht k
        assertEq ("lookup2 " ++ show k) (Just v2) r'

        forceType dummyArg ht


------------------------------------------------------------------------------
testNewAndInsert :: HashTest
testNewAndInsert prefix dummyArg =
    testProperty (prefix ++ "/newAndInsert") $
                 monadicIO $ forAllM arbitrary prop

  where
    prop :: (Int,Int,Int) -> PropertyM IO ()
    prop o@(k,v,v2) = do
        announceQ "newAndInsert" o
        ht <- run new

        nothing <- run $ lookup ht k
        assertEq ("lookup " ++ show k) Nothing nothing

        run $ insert ht k v
        r <- run $ lookup ht k
        assertEq ("lookup2 " ++ show k) (Just v) r

        run $ insert ht k v2
        r' <- run $ lookup ht k
        assertEq ("lookup3 " ++ show k) (Just v2) r'

        ctRef <- run $ newIORef (0::Int)
        run $ mapM_ (const $ modifyIORef ctRef (+1)) ht

        ct <- run $ readIORef ctRef
        assertEq "count = 1" 1 ct

        ct' <- run $ foldM (\i _ -> return $! i+1) (0::Int) ht
        assertEq "count2 = 1" 1 ct'

        forceType dummyArg ht


------------------------------------------------------------------------------
testGrowTable :: HashTest
testGrowTable prefix dummyArg =
    testProperty (prefix ++ "/growTable") $
                 monadicIO $ forAllM generator prop

  where
    generator = choose (32,2048)

    go n = new >>= go' (0::Int)
      where
        go' !i !ht | i >= n = return ht
                   | otherwise = do
            insert ht i i
            go' (i+1) ht


    f (!m,!s) (!k,!v) = return $! (max m k, v `seq` s+1)

    prop :: Int -> PropertyM IO ()
    prop n = do
        announceQ "growTable" n
        ht <- run $ go n
        i <- run $ generate $ choose (0,n-1)

        v <- run $ lookup ht i
        assertEq ("lookup " ++ show i) (Just i) v

        ct <- run $ foldM f (0::Int, 0::Int) ht
        assertEq "max + count" (n-1,n) ct
        forceType dummyArg ht


------------------------------------------------------------------------------
testDelete :: HashTest
testDelete prefix dummyArg =
    testProperty (prefix ++ "/delete") $
                 monadicIO $ forAllM generator prop

  where
    generator = choose (32,2048)

    go n = new >>= go' (0::Int)
      where
        go' !i !ht | i >= n = return ht
                   | otherwise = do
            insert ht i i

            case i of
              3  -> do
                       delete ht 2
                       delete ht 3
                       insert ht 2 2

              _  -> if i `mod` 2 == 0
                      then do
                        delete ht i
                        insert ht i i
                      else return ()

            go' (i+1) ht


    f (!m,!s) (!k,!v) = return $! (max m k, v `seq` s+1)

    prop :: Int -> PropertyM IO ()
    prop n = do
        announceQ "delete" n

        ht <- run $ go n

        i <- run $ generate $ choose (4,n-1)
        v <- run $ lookup ht i
        assertEq ("lookup " ++ show i) (Just i) v

        v3 <- run $ lookup ht 3
        assertEq ("lookup 3") Nothing v3

        ct <- run $ foldM f (0::Int, 0::Int) ht
        assertEq "max + count" (n-1,n-1) ct
        forceType dummyArg ht


------------------------------------------------------------------------------
testMutate :: HashTest
testMutate prefix dummyArg = testProperty (prefix ++ "/mutate") $
                             monadicIO $ forAllM arbitrary prop
  where
    prop :: ([(Int, Int)],  [(Int, [Int])]) -> PropertyM IO ()
    prop o@(seedList, testList) = do
      announceQ "mutate" o
      ht <- run $ fromList seedList
      Monad.mapM_ (testOne ht) testList


    upd n v = (fmap (+ n) v <|> pure n, ())

    testOne ht (k, values) = do
        pre . not . null $ values
        run $ mutate ht k (const (Nothing, ()))
        out1 <- run $ lookup ht k
        assertEq ("mutate deletes " ++ show k) Nothing out1
        out2 <- run $ do
            Monad.mapM_ (mutate ht k . upd) values
            (Just v) <- lookup ht k
            return $! v
        let s = sum values
        assertEq "mutate inserts correctly folded list value" s out2
        forceType dummyArg ht

testMutateGrow :: HashTest
testMutateGrow prefix dummyArg = testCase (prefix ++ "/mutateGrow") go
  where
    go = do
        tbl <- new
        forceType tbl dummyArg
        timeout_ 3000000 $ do
            let inputs = [0..128 :: Int]
            Monad.mapM_ (mutIns tbl) inputs
            l <- sort <$> toList tbl
            let expected = map (\i -> (i, i)) inputs
            assertEqual "mutate-grow" expected l
    mutIns tbl i = mutate tbl i (const (Just i, ()))

------------------------------------------------------------------------------
-- | What a 'mutateIO' callback does with the value it is given.
data MutateOp = MDelete      -- ^ remove the mapping
              | MSet Int     -- ^ insert or replace the value
              | MAdd Int     -- ^ add to an existing value, leave absent keys
              | MKeep        -- ^ leave the mapping as it is
              deriving Show


applyMutateOp :: MutateOp -> Maybe Int -> Maybe Int
applyMutateOp MDelete  _  = Nothing
applyMutateOp (MSet v) _  = Just v
applyMutateOp (MAdd n) mv = fmap (+ n) mv
applyMutateOp MKeep    mv = mv


-- | Keys come from a small range so that operations often hit existing
-- mappings; there are enough of them that inserts make the tables grow.
mutateIOGen :: QC.Gen ([(Int, Int)], [(Int, MutateOp)])
mutateIOGen = do
    seed <- dedupe <$> listOf ((,) <$> key <*> arbitrary)
    n    <- choose (0, 1000)
    ops  <- vectorOf n ((,) <$> key <*> op)
    return (seed, ops)
  where
    key = choose (0, 300)
    op  = frequency [ (2, return MDelete)
                    , (4, MSet <$> arbitrary)
                    , (2, MAdd <$> arbitrary)
                    , (1, return MKeep)
                    ]


------------------------------------------------------------------------------
-- | Runs random 'mutateIO' operations against a table and a sorted
-- association-list model. For each operation, the callback must be run
-- exactly once and see the current value, its result must be returned, and
-- the table must hold the value the callback chose. At the end the whole
-- table must match the model.
testMutateIO :: HashTest
testMutateIO prefix dummyArg =
    testProperty (prefix ++ "/mutateIO") $
                 monadicIO $ forAllM mutateIOGen prop

  where
    prop :: ([(Int, Int)], [(Int, MutateOp)]) -> PropertyM IO ()
    prop input@(seed, ops) = do
        announceQ "mutateIO" input
        ht <- run $ fromList seed
        forceType dummyArg ht
        model <- Monad.foldM (step ht) (sort seed) (zip [0 :: Int ..] ops)
        l <- run $ toList ht
        assertEq "toList after mutations" model (sort l)

    step ht model (i, (k, op)) = do
        calls <- run $ newIORef (0 :: Int)
        let old = snd <$> find ((== k) . fst) model
            new' = applyMutateOp op old
            callback mv = do
                modifyIORef calls (+ 1)
                return (applyMutateOp op mv, (i, mv))
        r <- run $ mutateIO ht k callback
        n <- run $ readIORef calls
        let what = "op " ++ show i ++ " (" ++ show op ++ " on key "
                   ++ show k ++ ")"
        assertEq (what ++ ": callback calls") 1 n
        assertEq (what ++ ": returned result, value seen by callback")
                 (i, old) r
        v <- run $ lookup ht k
        assertEq (what ++ ": lookup afterwards") new' v
        return $! case new' of
                    Nothing -> remove k model
                    Just x  -> modelInsert k x model


------------------------------------------------------------------------------
-- | A size hint for a list of the given length: zero, one, negative, much too
-- small, about right, much too big, or very large.
sizeHintGen :: Int -> QC.Gen Int
sizeHintGen len = frequency
    [ (1, return 0)
    , (1, return 1)
    , (1, choose (-100, -1))
    , (2, choose (2, max 2 (len `div` 4)))
    , (3, choose (max 0 (len - 5), len + 5))
    , (2, choose (len, 4 * len + 16))
    , (1, choose (10000, 100000))
    ]


-- | A list with repeated keys (later mappings win), a size hint for it, and
-- some of its keys to delete.
sizedTableGen :: QC.Gen (Int, [(Int, Int)], [Int])
sizedTableGen = do
    n    <- choose (0, 1500)
    kvs  <- vectorOf n ((,) <$> choose (0, 2000) <*> arbitrary)
    hint <- sizeHintGen n
    dels <- sublistOf (nub $ map fst kvs)
    return (hint, kvs, dels)


-- | What a table holds after inserting a list in order: sorted, with the last
-- value inserted for each key.
modelFromList :: Ord k => [(k, v)] -> [(k, v)]
modelFromList = foldl' (\m (k, v) -> modelInsert k v m) []


------------------------------------------------------------------------------
-- | Checks a table against a sorted model: 'toList' must give exactly the
-- model, and 'lookup' must find every model mapping.
assertMatchesModel :: ( C.HashTable h, Hashable k, Ord k, Show k
                      , Ord v, Show v ) =>
                      String -> IOHashTable h k v -> [(k, v)]
                   -> PropertyM IO ()
assertMatchesModel what ht model = do
    l <- sort <$> run (toList ht)
    when (l /= model) $
        fail $ what ++ ": missing " ++ show (model \\ l)
               ++ ", unexpected " ++ show (l \\ model)
    Monad.forM_ model $ \(k, v) -> do
        r <- run $ lookup ht k
        assertEq (what ++ ": lookup " ++ show k) (Just v) r


------------------------------------------------------------------------------
-- | A table made with 'newSized' works whatever the hint: inserting
-- (including past the hint, and replacing values) and deleting give the same
-- contents as a list model.
testNewSized :: HashTest
testNewSized prefix dummyArg =
    testProperty (prefix ++ "/newSized") $
                 monadicIO $ forAllM sizedTableGen prop

  where
    prop input@(hint, kvs, dels) = do
        announceQ "newSized" input
        ht <- run $ newSized hint
        forceType dummyArg ht
        assertMatchesModel ("newSized " ++ show hint ++ ", empty") ht []

        run $ Monad.mapM_ (uncurry $ insert ht) kvs
        let model = modelFromList kvs
        assertMatchesModel ("newSized " ++ show hint ++ ", after inserts")
                           ht model

        run $ Monad.mapM_ (delete ht) dels
        assertMatchesModel ("newSized " ++ show hint ++ ", after deletes")
                           ht (foldl' (flip remove) model dels)


------------------------------------------------------------------------------
-- | 'fromListWithSizeHint' gives the same table as 'fromList', whatever the
-- hint: the last value for each repeated key wins. The table must keep
-- working when more mappings are inserted and some are deleted.
testFromListWithSizeHint :: HashTest
testFromListWithSizeHint prefix dummyArg =
    testProperty (prefix ++ "/fromListWithSizeHint") $
                 monadicIO $ forAllM sizedTableGen prop

  where
    prop input@(hint, kvs, dels) = do
        announceQ "fromListWithSizeHint" input
        ht <- run $ fromListWithSizeHint hint kvs
        forceType dummyArg ht
        let what  = "fromListWithSizeHint " ++ show hint
            model = modelFromList kvs
        assertMatchesModel what ht model

        ht' <- run $ fromList kvs
        forceType dummyArg ht'
        l  <- sort <$> run (toList ht)
        l' <- sort <$> run (toList ht')
        assertEq (what ++ ": same contents as fromList") l' l

        -- Keys 3000 and up are not in kvs, so these are all new.
        let extra = [ (k, -k) | k <- [3000 .. 3000 + length kvs] ]
        run $ Monad.mapM_ (uncurry $ insert ht) extra
        run $ Monad.mapM_ (delete ht) dels
        let model' = foldl' (flip remove) (sort (model ++ extra)) dels
        assertMatchesModel (what ++ ", after more inserts and deletes")
                           ht model'


------------------------------------------------------------------------------
-- | 'computeOverhead' gives a finite, positive number of words per mapping
-- for a non-empty table, whatever its size hint, growth and deletions, and
-- 0 for an empty one (new, or emptied by deletes). The call must not change
-- the table.
testComputeOverhead :: HashTest
testComputeOverhead prefix dummyArg =
    testProperty (prefix ++ "/computeOverhead") $
                 monadicIO $ forAllM gen prop

  where
    -- Sometimes delete every key, to get tables that are empty but have
    -- been used.
    gen = do
        (hint, kvs, dels) <- sizedTableGen
        deleteAll <- frequency [(1, return True), (4, return False)]
        return (hint, kvs, if deleteAll then nub (map fst kvs) else dels)

    prop input@(hint, kvs, dels) = do
        announceQ "computeOverhead" input
        ht <- run $ newSized hint
        forceType dummyArg ht
        checkOverhead ht "new table" []

        run $ Monad.mapM_ (uncurry $ insert ht) kvs
        let model = modelFromList kvs
        checkOverhead ht "after inserts" model

        run $ Monad.mapM_ (delete ht) dels
        checkOverhead ht "after deletes" (foldl' (flip remove) model dels)

    checkOverhead ht what model = do
        o <- run $ computeOverhead ht
        let ok | null model = o == 0
               | otherwise  = not (isNaN o || isInfinite o) && o > 0
        when (not ok) $
            fail $ "computeOverhead " ++ what ++ " with " ++ show (length model)
                   ++ " mappings: " ++ show o
        assertMatchesModel ("computeOverhead " ++ what) ht model


------------------------------------------------------------------------------
-- | A key whose hash depends only on 'colHash', so that keys with different
-- 'colId's can be made to collide. Equality compares both fields.
data Collider = Collider { colHash :: !Int, colId :: !Int }
              deriving (Eq, Ord, Show)

instance Hashable Collider where
    hashWithSalt s = hashWithSalt s . colHash


-- | How a key id is turned into the value its hash is computed from.
data HashScheme
    = Groups Int     -- ^ ids in groups of this size share their whole hash
    | LowBits Int    -- ^ every hash has the same low 16 bits (this value),
                     --   so the 16-bit hash codes the basic and cuckoo
                     --   tables store are all equal, and the linear table
                     --   puts every key in one bucket
    | Distinct       -- ^ no deliberate collisions
    deriving Show


collider :: HashScheme -> Int -> Collider
collider (Groups g)  i = Collider (i `div` g) i
collider (LowBits c) i = Collider (i * 65536 + c) i
collider Distinct    i = Collider i i


hashSchemeGen :: QC.Gen HashScheme
hashSchemeGen = frequency
    [ (2, Groups <$> choose (2, 8))
      -- Two cache lines of the cuckoo table hold 64 hash codes, so this is
      -- the most keys with one hash it can store.
    , (2, Groups <$> choose (24, 64))
    , (3, LowBits <$> elements [0, 1, 2, 65535])
    , (1, return Distinct)
    ]


------------------------------------------------------------------------------
-- | Tables give the right answers when keys' hashes collide: in whole, or
-- in the low bits the tables use for their stored hash codes and bucket
-- indices. Random inserts, deletes and mutates are checked against a list
-- model, as are lookups of absent keys that collide with present ones. A
-- table that hangs or grows without bound fails rather than stalling the
-- test suite.
testHashCollisions :: HashTest
testHashCollisions prefix dummyArg =
    testProperty (prefix ++ "/hashCollisions") $
                 within 30000000 $
                 monadicIO $ forAllM gen prop

  where
    gen = (,) <$> hashSchemeGen <*> sizeOpsGen

    prop input@(scheme, (seed, ops)) = do
        announceQ "hashCollisions" input
        let key  = collider scheme
            kvs  = [ (key i, v) | (i, v) <- seed ]
        ht <- run $ fromList kvs
        forceType dummyArg ht
        let model0 = modelFromList kvs
        assertMatchesModel (show scheme ++ " after fromList") ht model0

        model <- Monad.foldM (step key ht) model0 ops
        assertMatchesModel (show scheme ++ " after operations") ht model

        -- Ids past the generated key range: absent, but colliding with
        -- present keys under every scheme but Distinct.
        Monad.forM_ [501 .. 520] $ \i -> do
            r <- run $ lookup ht (key i)
            assertEq (show scheme ++ ": lookup absent " ++ show (key i))
                     Nothing r

    step key ht model op = case op of
        SInsert i v -> do
            run $ insert ht (key i) v
            return $! modelInsert (key i) v model
        SDelete i -> do
            run $ delete ht (key i)
            return $! remove (key i) model
        SMutate i mop -> do
            let k = key i
            run $ mutate ht k (\mv -> (applyMutateOp mop mv, ()))
            let old = snd <$> find ((== k) . fst) model
            return $! case applyMutateOp mop old of
                        Nothing -> remove k model
                        Just x  -> modelInsert k x model


------------------------------------------------------------------------------
-- | More keys with one hash than the cuckoo table can hold (64, two cache
-- lines), mixed with ordinary keys. No table may silently lose a key: after
-- every insert, every key inserted so far must be in the table. An insert
-- may instead throw an 'ErrorCall', but only once more than 64 keys would
-- share a hash; the table's contents are unspecified after that, so the
-- test stops there.
testHashOverflow :: HashTest
testHashOverflow prefix dummyArg =
    testProperty (prefix ++ "/hashOverflow") $
                 within 30000000 $
                 monadicIO $ forAllM gen prop

  where
    gen = do
        n      <- choose (65, 72)
        m      <- choose (0, 200)
        order  <- shuffle $ [ Collider 0 i | i <- [1 .. n] ]
                            ++ [ Collider j j | j <- [1000 .. 1000 + m] ]
        return order

    prop keys = do
        announceQ "hashOverflow" keys
        ht <- run new
        forceType dummyArg ht
        go ht [] (zip keys [0 :: Int ..])

    go _ _ [] = return ()
    go ht model ((k, v) : rest) = do
        r <- run $ try (insert ht k v)
        case r of
          Left (ErrorCall msg) -> do
              let sharing = 1 + length [ () | (k', _) <- model
                                            , colHash k' == colHash k ]
              when (sharing <= 64) $
                  fail $ "insert " ++ show k ++ " threw with only "
                         ++ show sharing ++ " keys sharing its hash: " ++ msg
          Right () -> do
              let model' = modelInsert k v model
              assertMatchesModel ("after inserting " ++ show k) ht model'
              go ht model' rest


------------------------------------------------------------------------------
-- | 'mapM_' runs its action exactly once per mapping, and 'foldM' threads
-- its accumulator through every mapping in the same order 'mapM_' visits
-- them. Checked on tables with assorted size hints, replaced values and
-- deleted mappings, including empty ones.
testFoldMapM :: HashTest
testFoldMapM prefix dummyArg =
    testProperty (prefix ++ "/foldMapM") $
                 monadicIO $ forAllM sizedTableGen prop

  where
    prop input@(hint, kvs, dels) = do
        announceQ "foldMapM" input
        ht <- run $ newSized hint
        forceType dummyArg ht
        run $ Monad.mapM_ (uncurry $ insert ht) kvs
        run $ Monad.mapM_ (delete ht) dels
        let model = foldl' (flip remove) (modelFromList kvs) dels

        visitedRef <- run $ newIORef []
        run $ mapM_ (\kv -> modifyIORef visitedRef (kv :)) ht
        visited <- reverse <$> run (readIORef visitedRef)
        assertEq "mapM_ visits each mapping once" model (sort visited)

        folded <- reverse <$> run (foldM (\acc kv -> return (kv : acc)) [] ht)
        assertEq "foldM visits mappings in mapM_'s order" visited folded

        valueSum <- run $ foldM (\acc (_, v) -> return $! acc + toInteger v)
                             (0 :: Integer) ht
        assertEq "foldM sum of values" (sum $ map (toInteger . snd) model)
                 valueSum

        seed <- run $ foldM (\acc _ -> return (acc + 1)) (42 :: Int) ht
        assertEq "foldM count from 42" (42 + length model) seed


------------------------------------------------------------------------------
-- | Tests of functions only the basic hash table exports.
basicOnlyTests :: TestTree
basicOnlyTests = testGroup "basic-only" [testBasicSize]


-- | An operation that changes, or may change, the number of mappings.
data SizeOp = SInsert Int Int
            | SDelete Int
            | SMutate Int MutateOp
            deriving Show


-- | Keys come from a small range so that inserts often replace a mapping and
-- deletes often find one; there are enough operations to grow the table
-- several times and to fill it with deleted slots, which forces rehashes.
sizeOpsGen :: QC.Gen ([(Int, Int)], [SizeOp])
sizeOpsGen = do
    seed <- listOf ((,) <$> key <*> arbitrary)
    n    <- choose (0, 2000)
    ops  <- vectorOf n op
    return (seed, ops)
  where
    key = choose (0, 500)
    op  = frequency
            [ (4, SInsert <$> key <*> arbitrary)
            , (3, SDelete <$> key)
            , (2, SMutate <$> key <*> elements [ MDelete, MSet 0, MAdd 1
                                                , MKeep ])
            ]


------------------------------------------------------------------------------
-- | 'Data.HashTable.ST.Basic.size' is the number of mappings in the table:
-- after 'fromList' (with repeated keys) and after every insert, delete and
-- mutate, it must equal the length of a list model.
testBasicSize :: TestTree
testBasicSize = testProperty "basic/size" $
                monadicIO $ forAllM sizeOpsGen prop
  where
    prop :: ([(Int, Int)], [SizeOp]) -> PropertyM IO ()
    prop input@(seed, ops) = do
        announceQ "basic/size" input
        ht <- run (fromList seed :: IO (BasicHashTable Int Int))
        let model0 = modelFromList seed
        checkSize ht "after fromList" model0
        model <- Monad.foldM (step ht) model0 (zip [0 :: Int ..] ops)
        l <- sort <$> run (toList ht)
        assertEq "toList after operations" model l

    checkSize ht what model = do
        n <- run $ stToIO $ Basic.size ht
        assertEq ("size " ++ what) (length model) n

    step ht model (i, op) = do
        model' <- case op of
            SInsert k v -> do
                run $ insert ht k v
                return $! modelInsert k v model
            SDelete k -> do
                run $ delete ht k
                return $! remove k model
            SMutate k mop -> do
                run $ mutate ht k (\mv -> (applyMutateOp mop mv, ()))
                let old = snd <$> find ((== k) . fst) model
                return $! case applyMutateOp mop old of
                            Nothing -> remove k model
                            Just x  -> modelInsert k x model
        checkSize ht ("after op " ++ show i ++ " (" ++ show op ++ ")") model'
        return model'


------------------------------------------------------------------------------
data Action = Lookup Int
            | Insert Int
            | Delete Int
            deriving Show


timeout_ :: Int -> IO a -> IO ()
#if defined(PORTABLE) || defined(wasm32_HOST_ARCH)
timeout_ t m = timeout t m >>= maybe (assertFailure "timeout")
                                     (const $ return ())
#else

foreign import ccall safe "suicide"
  c_suicide :: Ptr CInt -> CInt -> IO ()


-- Foreign thread can get blocked here, stalling progress. We'll make damned
-- sure we bomb out.
timeout_ t m = do
    ptr <- malloc
    poke ptr 1
    forkOS $ suicide ptr
    threadDelay 1000
    r <- timeout t m
    poke ptr 0
    maybe (assertFailure "timeout")
          (const $ return ())
          r
  where
    suicide ptr = do
        c_suicide ptr $ toEnum t
        free ptr
#endif

applyAction :: forall h . C.HashTable h =>
               IOHashTable h Int () -> Action -> IO ()
applyAction tbl (Lookup key) = lookup tbl key >> return ()
applyAction tbl (Insert key) = insert tbl key ()
applyAction tbl (Delete key) = delete tbl key


testForwardSearch3 :: HashTest
testForwardSearch3 prefix dummyArg = testCase (prefix ++ "/forwardSearch3") go
  where
    go = do
        tbl <- new
        forceType tbl dummyArg
        timeout_ 3000000 $
            foldM_ (\t k -> applyAction t k >> return t) tbl testData

    testData =
      [ Insert 65
      , Insert 66
      , Insert 67
      , Insert 74
      , Insert 75
      , Insert 76
      , Insert 77
      , Insert 79
      , Insert 80
      , Insert 81
      , Insert 82
      , Insert 83
      , Insert 84
      , Delete 81
      , Delete 82
      , Insert 85
      , Insert 86
      , Insert 87
      , Insert 88
      , Insert 89
      , Insert 90
      , Insert 78
      , Insert 93
      , Insert 94
      , Insert 95
      , Insert 96
      , Insert 97
      , Insert 92
      , Delete 93
      , Delete 94
      , Delete 95
      , Delete 96
      , Insert 99
      , Insert 100
      , Insert 101
      , Insert 102
      , Insert 103
      , Insert 104
      , Insert 98
      , Insert 91
      , Insert 108
      , Insert 109
      , Insert 110
      , Insert 111
      ]


testNastyFullLookup :: HashTest
testNastyFullLookup prefix dummyArg = testCase (prefix ++ "/nastyFullLookup") go
  where
    go = do
        tbl <- new
        forceType tbl dummyArg
        timeout_ 3000000 $
            foldM_ (\t k -> applyAction t k >> return t) tbl testData

    testData =
      [ Insert 28
      , Insert 27
      , Insert 30
      , Insert 31
      , Insert 32
      , Insert 33
      , Insert 34
      , Insert 29
      , Insert 36
      , Insert 37
      , Delete 34
      , Delete 29
      , Insert 38
      , Insert 39
      , Insert 40
      , Insert 35
      , Delete 39
      , Insert 42
      , Insert 43
      , Delete 40
      , Delete 35
      , Insert 44
      , Insert 45
      , Insert 41
      , Insert 48
      , Insert 47
      , Insert 50
      , Insert 51
      , Insert 52
      , Insert 49
      , Insert 54
      , Insert 53
      , Insert 56
      , Insert 55
      , Insert 58
      , Insert 57
      , Insert 60
      , Insert 59
      , Delete 60
      , Insert 62
      , Insert 61
      , Insert 63
      , Insert 46
      , Lookup 66
      ]


------------------------------------------------------------------------------
-- | Generates a key-value list with unique keys, and a subset of those keys
-- to delete after inserting. Sizes go well past the default table size so
-- that the tables grow (and, for the linear table, split buckets) and leave
-- deleted slots behind.
indexTestGen :: QC.Gen ([(Int, Int)], [Int])
indexTestGen = do
    n    <- choose (0, 1500)
    kvs  <- dedupe <$> vectorOf n ((,) <$> choose (minBound, maxBound)
                                       <*> arbitrary)
    dels <- sublistOf (map fst kvs)
    return (kvs, dels)


------------------------------------------------------------------------------
-- | Builds a table by inserting the given list and then deleting the given
-- keys. Returns the table and the sorted list of mappings left in it.
buildIndexTestTable :: C.HashTable h =>
                       FixedTableType h
                    -> ([(Int, Int)], [Int])
                    -> PropertyM IO (IOHashTable h Int Int, [(Int, Int)])
buildIndexTestTable dummyArg (kvs, dels) = do
    ht <- run new
    forceType dummyArg ht
    run $ Monad.mapM_ (uncurry $ insert ht) kvs
    run $ Monad.mapM_ (delete ht) dels
    let live = foldl' (flip remove) (sort kvs) dels
    return (ht, live)


------------------------------------------------------------------------------
-- | For every key in the table, 'lookupIndex' returns an index at which
-- 'nextByIndex' finds that exact mapping. Deleted keys have no index.
testLookupIndex :: HashTest
testLookupIndex prefix dummyArg =
    testProperty (prefix ++ "/lookupIndex") $
                 monadicIO $ forAllM indexTestGen prop

  where
    prop input@(_, dels) = do
        announceQ "lookupIndex" input
        (ht, live) <- buildIndexTestTable dummyArg input

        Monad.forM_ live $ \(k, v) -> do
            mbIx <- run $ lookupIndex ht k
            case mbIx of
              Nothing -> fail $ "lookupIndex " ++ show k ++ ": got Nothing"
              Just ix -> do
                  r <- run $ nextByIndex ht ix
                  assertEq ("nextByIndex (lookupIndex " ++ show k ++ ")")
                           (Just (ix, k, v)) r

        Monad.forM_ dels $ \k -> do
            mbIx <- run $ lookupIndex ht k
            assertEq ("lookupIndex of deleted key " ++ show k) Nothing mbIx


------------------------------------------------------------------------------
-- | Starting at index 0 and repeatedly calling 'nextByIndex' with the
-- previous index plus one visits every mapping exactly once, in strictly
-- increasing index order, and agrees with 'lookupIndex' along the way.
testNextByIndexWalk :: HashTest
testNextByIndexWalk prefix dummyArg =
    testProperty (prefix ++ "/nextByIndexWalk") $
                 monadicIO $ forAllM indexTestGen prop

  where
    prop input = do
        announceQ "nextByIndexWalk" input
        (ht, live) <- buildIndexTestTable dummyArg input

        visited <- sort <$> walk ht (length live) Nothing 0 []
        when (visited /= live) $
            fail $ "nextByIndex walk: missed " ++ show (live \\ visited)
                   ++ ", unexpected " ++ show (visited \\ live)

    -- 'budget' bounds the walk so that a bug cannot make it loop forever.
    walk ht !budget lastIx !i acc = do
        r <- run $ nextByIndex ht i
        case r of
          Nothing -> return acc
          Just (ix, k, v) -> do
              when (budget <= 0) $
                  fail $ "nextByIndex returned more mappings than the "
                         ++ "table holds, at index " ++ show ix
              when (ix < i) $
                  fail $ "nextByIndex " ++ show i ++ " returned smaller index "
                         ++ show ix
              when (maybe False (ix <=) lastIx) $
                  fail $ "index " ++ show ix ++ " visited twice"
              mbIx <- run $ lookupIndex ht k
              assertEq ("lookupIndex " ++ show k) (Just ix) mbIx
              walk ht (budget - 1 :: Int) (Just ix) (ix + 1) ((k, v) : acc)


------------------------------------------------------------------------------
initializeRNG :: PropertyM IO GenIO
initializeRNG = run createSystemRandom


------------------------------------------------------------------------------
dedupe :: (Ord k, Ord v, Eq k) => [(k,v)] -> [(k,v)]
dedupe l = go0 $ sort l
  where
    go0 []     = []
    go0 (x:xs) = go id x xs

    go !dl !lastOne [] = (dl . (lastOne:)) []

    go !dl !lastOne@(!lx,_) ((x,v):xs) =
        if lx == x
          then go dl lastOne xs
          else go (dl . (lastOne:)) (x,v) xs


------------------------------------------------------------------------------
-- | Inserts into a sorted association list, replacing any mapping for the key.
modelInsert :: Ord k => k -> v -> [(k, v)] -> [(k, v)]
modelInsert k v m = insertBy (\a b -> compare (fst a) (fst b)) (k, v)
                             (remove k m)


------------------------------------------------------------------------------
-- assumption: list is sorted.
remove :: (Ord k, Eq k) => k -> [(k,v)] -> [(k,v)]
remove m l = go id l
  where
    go !dl [] = dl []
    go !dl ll@((k,v):xs) =
        case compare k m of
             LT -> go (dl . ((k,v):)) xs
             EQ -> go dl xs
             GT -> dl ll


------------------------------------------------------------------------------
shuffleVector :: GenIO -> Vector k -> Vector k
shuffleVector rng v = if V.null v then v else V.modify go v
  where
    !n = V.length v

    go mv = f (n-1)
      where
        -- note: inclusive
        pickOne b = unsafeIOToST $ uniformR (0,b) rng

        swap = MV.unsafeSwap mv

        f 0  = return ()
        f !k = do
            idx <- pickOne k
            swap k idx
            f (k-1)
