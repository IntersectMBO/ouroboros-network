-- | The lock the lanes of a bearer write through: its pure core under every
-- order the lanes may come for it in, and the lock itself in simulation.
--
module Test.Mux.WriteLock (tests) where

import Control.Concurrent.Class.MonadSTM.Strict
import Control.Monad
import Control.Monad.Class.MonadAsync
import Control.Monad.Class.MonadThrow
import Control.Monad.Class.MonadTimer.SI
import Control.Monad.IOSim (runSimOrThrow)
import Data.List as List (foldl')
import Data.Maybe (isJust)

import Network.Mux.Egress

import Test.QuickCheck
import Test.Tasty
import Test.Tasty.QuickCheck (testProperty)

tests :: TestTree
tests =
  testGroup "Network.Mux.Egress.WriteLock"
    [ testProperty "one lane holds the lock; a lane waiting is passed by each other lane once at most; the lane waiting longest takes a free lock; none takes a broken one"
                   prop_lock_core
    , testProperty "writes never overlap, none starts after one that did not complete, and all complete when none fails"
                   prop_lock_writes
    ]

--
-- The pure core
--

-- | What a lane's muxer, or its end, does to the lock.
data Op = Try Lane        -- ^ come for the lock, or ask again while waiting
        | Release         -- ^ the holder's write completed
        | Break           -- ^ the holder's write did not
        | Cancel Lane     -- ^ a waiting lane gives up
  deriving (Eq, Show)

newtype Ops = Ops [Op]
  deriving Show

instance Arbitrary Ops where
  arbitrary = Ops <$> listOf (frequency [ (32, Try <$> lane), (20, pure Release)
                                        , (4, Cancel <$> lane), (1, pure Break) ])
    where
      lane :: Gen Lane
      lane = elements [minBound .. maxBound]
  shrink (Ops ops) = Ops <$> shrinkList (const []) ops

-- | What the lock did: a lane took it, or began to wait.
data Did = Took Lane | Waits Lane | Left_ Lane | Freed | Broke
  deriving (Eq, Show)

-- | The model: the holder, the lanes waiting, the first to come first, and
-- whether the lock is broken.
data Model = Model {
    mHolder  :: Maybe Lane,
    mWaiting :: [Lane],
    mBroken  :: Bool
  }

-- | The operations applied to the lock and to the model, the holder and the
-- lanes waiting never trying again out of turn: what the lock did, and the
-- steps on which it and the model disagreed.
runOps :: [Op] -> ([Did], [String])
runOps = go lockFree (Model Nothing [] False)
  where
    go :: LockState Lane -> Model -> [Op] -> ([Did], [String])
    go _ _ [] = ([], [])
    go st m (op : ops) = case op of
      Try k
        | mHolder m == Just k -> go st m ops
        | otherwise ->
            let may = not (mBroken m) && mHolder m == Nothing
                      && take 1 (mWaiting m ++ [k]) == [k]
            in case lockTake k st of
                 Just st' ->
                   let (ds, es) = go st' m { mHolder = Just k, mWaiting = filter (/= k) (mWaiting m) } ops
                   in (Took k : ds, [ "taken out of turn: " ++ show k | not may ] ++ es)
                 Nothing  ->
                   let waiting = k `elem` mWaiting m
                       (ds, es) = go (lockArrive k st)
                                     m { mWaiting = if waiting then mWaiting m else mWaiting m ++ [k] } ops
                   in ([ Waits k | not waiting ] ++ ds, [ "not taken in turn: " ++ show k | may ] ++ es)
      Release
        | isJust (mHolder m) -> step Freed (lockRelease st) m { mHolder = Nothing } ops
        | otherwise          -> go st m ops
      Break
        | isJust (mHolder m) -> step Broke (lockBreak st) m { mHolder = Nothing, mBroken = True } ops
        | otherwise          -> go st m ops
      Cancel k
        | k `elem` mWaiting m -> step (Left_ k) (lockLeave k st) m { mWaiting = filter (/= k) (mWaiting m) } ops
        | otherwise           -> go st m ops

    step :: Did -> LockState Lane -> Model -> [Op] -> ([Did], [String])
    step d st m ops = let (ds, es) = go st m ops in (d : ds, es)

-- | Under every order of the lanes' steps: the lock is taken only when free,
-- by the lane that waited longest, and whenever that lane asks; so a lane
-- waiting sees each other lane take the lock once at most before its turn.
-- A broken lock is never taken.
prop_lock_core :: Ops -> Property
prop_lock_core (Ops ops) =
    checkCoverage $
    cover 5  (any ((>= 2) . snd) passes) "a lane passed by two lanes" $
    cover 10 (Broke `elem` did)              "a lock broken" $
    cover 20 (any isLeft did)                "a waiting lane gives up" $
    cover 20 (retaken did)                   "a lane back for the lock while another waits" $
    counterexample (show did) $
         counterexample (unlines wrong) (null wrong)
    .&&. counterexample ("passed more than once: " ++ show passes)
           (all ((<= 1) . fst) passes)
    .&&. counterexample "taken after it broke"
           (null [ () | Took _ <- drop 1 (dropWhile (/= Broke) did) ])
  where
    (did, wrong) = runOps ops

    isLeft :: Did -> Bool
    isLeft (Left_ _) = True
    isLeft _         = False

    -- for every wait of a lane: the most often one other lane took the lock
    -- meanwhile, and how many others did
    passes :: [(Int, Int)]
    passes =
      [ (maximum (0 : map snd counts), length counts)
      | (i, Waits k) <- zip [0 :: Int ..] did
      , let during = takeWhile (\d -> d /= Took k && d /= Left_ k) (drop (i + 1) did)
            counts = [ (j, length [ () | Took j' <- during, j' == j ])
                     | j <- [minBound .. maxBound], j /= k, Took j `elem` during ] ]

    -- a lane that wrote comes again while another still waits
    retaken :: [Did] -> Bool
    retaken ds = or [ True
                    | (i, Took k) <- zip [0 :: Int ..] ds
                    , (j, Waits k') <- zip [0 ..] ds, j > i, k' == k
                    , Waits _ : _ <- [ filter isWaits (take (j - i) (drop i ds)) ] ]
      where
        isWaits (Waits _) = True
        isWaits _         = False

--
-- The lock in simulation
--

-- | A lane's writes: before each a pause, then how long it writes and
-- whether it fails.
data Writer = Writer Lane [(Int, Int, Bool)]
  deriving Show

-- | The writers, one per lane, and lanes cancelled, each at an instant.
data Writers = Writers [Writer] [(Lane, Int)]
  deriving Show

instance Arbitrary Writers where
  arbitrary = do
    lanes   <- sublistOf [minBound .. maxBound] `suchThat` (not . null)
    writers <- forM lanes $ \l ->
      Writer l <$> (choose (0, 12) >>= \n -> vectorOf n $
                      (,,) <$> frequency [ (2, pure 0), (1, choose (0, 5)) ]
                           <*> choose (1, 5)
                           <*> frequency [ (150, pure False), (1, pure True) ])
    let whole = sum [ g + d | Writer _ xs <- writers, (g, d, _) <- xs ]
    cancels <- frequency
      [ (1, pure [])
      , (2, sublistOf lanes >>= mapM (\l -> (,) l <$> choose (0, whole))) ]
    return (Writers writers cancels)
  shrink (Writers ws cs) =
       [ Writers ws' [ c | c@(l, _) <- cs, l `elem` [ l' | Writer l' _ <- ws' ] ]
       | ws' <- shrinkList shrinkWriter ws, not (null ws') ]
    ++ [ Writers ws cs' | cs' <- shrinkList (const []) cs ]
    where
      shrinkWriter (Writer l xs) =
        [ Writer l xs' | xs' <- shrinkList (\(g, d, f) -> [ (g, d, False) | f ]) xs ]

data Event = Came Lane | Started Lane | Ended Lane | Failed Lane
  deriving (Eq, Show)

-- | Lanes writing through the lock, some failing, some cancelled as they
-- wait or write: no write starts while another runs, none after a write
-- that did not complete; and when every write completes, every lane not
-- cancelled writes all it has, a cancelled lane's place in the line
-- notwithstanding.
prop_lock_writes :: Writers -> Property
prop_lock_writes (Writers writers cancels) =
    checkCoverage $
    cover 10 failed                           "a write that did not complete" $
    cover 5  (not failed && not (null cancels)) "a lane cancelled, no write failing" $
    cover 3  cancelledWaiting                 "a lane cancelled while it waits" $
    cover 30 contended                        "a lane waits for the lock" $
    counterexample (show events) $
         counterexample "writes overlap" (exclusive events)
    .&&. counterexample "a write after one that did not complete"
           (null [ () | Started _ <- drop 1 (dropWhile (not . isFailed) events) ])
    .&&. counterexample "a lane did not write all it had"
           (failed || and [ length [ () | Ended l' <- events, l' == l ] == length xs
                          | Writer l xs <- writers, l `notElem` map fst cancels ])
  where
    events :: [Event]
    events = runSimOrThrow $ do
      lock <- newWriteLock
      logV <- newTVarIO []
      let note e = atomically (modifyTVar logV (e :))
          ms :: Int -> DiffTime
          ms n = fromIntegral n / 1000
      threads <- forM writers $ \(Writer l xs) ->
        fmap ((,) l) $ async $
          forM_ xs $ \(gap, dur, fails) -> do
            threadDelay (ms gap)
            note (Came l)
            withWriteLock lock l $
              (do note (Started l)
                  threadDelay (ms dur)
                  when fails $ throwIO (userError "write")
                  -- masked, so the end is noted with the write complete
                  mask_ (note (Ended l)))
                `onException` note (Failed l)
      cancellers <- forM cancels $ \(l, at) -> async $ do
        threadDelay (ms at)
        mapM_ (cancel . snd) (filter ((== l) . fst) threads)
      mapM_ wait cancellers
      -- a broken lock leaves its lanes waiting: give them the time all the
      -- writes take, and more
      threadDelay (ms (1 + sum [ g + d | Writer _ xs <- writers, (g, d, _) <- xs ]))
      forM_ threads $ \(_, a) -> cancel a >> void (waitCatch a)
      reverse <$> readTVarIO logV

    isFailed :: Event -> Bool
    isFailed (Failed _) = True
    isFailed _          = False

    failed :: Bool
    failed = any isFailed events

    -- a write starts only with none running
    exclusive :: [Event] -> Bool
    exclusive = snd . List.foldl' step (Nothing, True)
      where
        step :: (Maybe Lane, Bool) -> Event -> (Maybe Lane, Bool)
        step (running, ok) (Started l) = (Just l, ok && running == Nothing)
        step (_, ok)       (Ended _)   = (Nothing, ok)
        step (_, ok)       (Failed _)  = (Nothing, ok)
        step acc           (Came _)    = acc

    -- a lane came while another's write ran
    contended :: Bool
    contended = or [ True
                   | (i, Came l) <- zip [0 :: Int ..] events
                   , (Started l', since) : _ <- [ [ (e, rest) | (e@(Started _), rest) <- backwards i ] ]
                   , l' /= l
                   , Ended l' `notElem` since, Failed l' `notElem` since ]
      where
        -- the events before the @i@th, the latest first, each with those
        -- between it and the @i@th
        backwards :: Int -> [(Event, [Event])]
        backwards i = [ (events !! j, take (i - j - 1) (drop (j + 1) events)) | j <- [i - 1, i - 2 .. 0] ]

    -- a cancelled lane whose last word is that it came
    cancelledWaiting :: Bool
    cancelledWaiting = not failed && or
      [ True
      | (l, _) <- cancels
      , Came l' : _ <- [ reverse [ e | e <- events, laneOf' e == l ] ]
      , l' == l ]

    laneOf' :: Event -> Lane
    laneOf' (Came l)    = l
    laneOf' (Started l) = l
    laneOf' (Ended l)   = l
    laneOf' (Failed l)  = l
