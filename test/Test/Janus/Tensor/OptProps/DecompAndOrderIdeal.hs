{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Hedgehog algebraic exactness & soundness property tests for:
--
-- 1. "Janus.Tensor.Compile.Algebra.OrderIdeal" (Birkhoff distributive lattice
--    A* minimum-peak-memory scheduler & betweenness lower bounds vs. exact
--    brute-force enumeration over all linear extensions).
-- 2. "Janus.Tensor.Compile.Algebra.GraphDecomp" (structured cospan parallel
--    tensor product, directed frontier series separator, and Weisfeiler–Lehman
--    periodic-chain quotient with verified isomorphism bijections).
-- 3. End-to-end Phase-1 ILP soundness for periodic chains, Big-M-free lazy
--    multicut anchor separation, and 2D complex FFT row-local + zero-copy
--    transpose interaction (regression for ScaleBench @schrodinger@).
module Test.Janus.Tensor.OptProps.DecompAndOrderIdeal
  ( hprop_birkhoff_order_ideal_exact_vs_bruteforce,
    hprop_order_ideal_edge_cases_and_dup_cons,
    hprop_cospan_parallel_and_series_soundness,
    hprop_periodic_chain_wl_isomorphism,
    hprop_graph_decomp_last_boundary_and_cycles,
    hprop_phase1_periodic_chain_parity,
    hprop_phase1_anchor_mutex_lazy_multicut,
    hprop_phase1_row_local_zctr_no_fallback,
  )
where

import Data.Bits (bit, (.|.))
import Data.Complex (Complex (..))
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.List (minimumBy, sort)
import Data.Ord (comparing)
import qualified Data.Set as Set
import qualified Data.Vector.Unboxed as VU
import Hedgehog
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import Janus.Tensor
import Janus.Tensor.Compile.Algebra.GraphDecomp
  ( CospanF (..),
    CospanTree (..),
    DagView (..),
    DecompConfig (..),
    RepeatSpec (..),
    decomposeDag,
    decomposeParallel,
    decomposeSeries,
    defaultDecompConfig,
    detectPeriodicChain,
  )
import Janus.Tensor.Compile.Algebra.OrderIdeal
  ( NodePeakBounds (..),
    OIBuf (..),
    OrderIdealResult (..),
    activeOIBufs,
    computeNodePeakBounds,
    solveOrderIdealMinPeak,
  )
import Janus.Tensor.DSL (inputTab)

--------------------------------------------------------------------------------
-- 1. Birkhoff Order-Ideal A* Exactness vs. Brute Force Over All Linear Extensions
--------------------------------------------------------------------------------

-- | Evaluate exact (peakBytes, reuseBytes) of a valid topological order.
evalLinearExt :: Int -> [OIBuf] -> VU.Vector Int -> [Int] -> (Int, Int)
evalLinearExt n bufs extraVec ord =
  let active = activeOIBufs bufs
      stepOf = IM.fromList (zip ord [0 :: Int ..])
      spanOf b =
        let tu = maybe 0 (stepOf IM.!) (oibProd b)
            lastC =
              if oibPinned b
                then n - 1
                else case oibCons b of
                  [] -> tu
                  cs -> maximum (map (stepOf IM.!) cs)
         in (tu, lastC, oibSizeBytes b)
      spans = map spanOf active
      pk =
        maximum $
          0
            : [ sum [sz | (tu, lc, sz) <- spans, t >= tu && t <= lc]
                  + extraVec VU.! (ord !! t)
                | t <- [0 .. n - 1]
              ]
      ru = sum [sz * max 1 (lc - tu + 1) | (tu, lc, sz) <- spans]
   in (pk, ru)

-- | Enumerate every valid linear extension of a small DAG @[0 .. n-1]@.
allLinearExts :: Int -> [(Int, Int)] -> [[Int]]
allLinearExts n edges = go 0 []
  where
    predArr =
      IM.fromListWith
        (.|.)
        ([(i, 0 :: Int) | i <- [0 .. n - 1]] <> [(v, bit u) | (u, v) <- edges])
    allBits = bit n - 1
    go mask acc
      | mask == allBits = [reverse acc]
      | otherwise =
          concat
            [ go (mask .|. bit c) (c : acc)
              | c <- [0 .. n - 1],
                (mask .&. bit c) == 0,
                let pm = IM.findWithDefault 0 c predArr,
                (pm .&. mask) == pm
            ]
    (.&.) :: Int -> Int -> Int
    a .&. b = IS.foldl' (\x i -> x .|. bit i) 0 (IS.intersection (bitsToSet a) (bitsToSet b))
    bitsToSet m = IS.fromList [i | i <- [0 .. n - 1], (m `div` bit i) `mod` 2 == 1]

hprop_birkhoff_order_ideal_exact_vs_bruteforce :: Property
hprop_birkhoff_order_ideal_exact_vs_bruteforce = withTests 80 . property $ do
  n <- forAll (Gen.int (Range.linear 4 7))
  -- Generate random DAG edges u < v
  rawEdges <-
    forAll $
      Gen.subsequence [(u, v) | u <- [0 .. n - 1], v <- [u + 1 .. n - 1]]
  -- Generate random buffers (pre-existing & internal, single & multi-consumer, pinned & unpinned)
  nBufs <- forAll (Gen.int (Range.linear 2 10))
  bufs <-
    forAll $
      mapM
        ( \bid -> do
            hasProd <- Gen.bool
            mProd <- if hasProd then Just <$> Gen.int (Range.linear 0 (n - 1)) else pure Nothing
            let minCons = maybe 0 (+ 1) mProd
            cons <-
              if minCons <= n - 1
                then Gen.subsequence [minCons .. n - 1]
                else pure []
            pinned <- Gen.bool
            sz <- (* 64) <$> Gen.int (Range.linear 1 32)
            pure (OIBuf bid mProd cons pinned sz)
        )
        [0 .. nBufs - 1]
  extras <- forAll (Gen.list (Range.singleton n) ((* 64) <$> Gen.int (Range.linear 0 16)))
  let extraVec = VU.fromList extras
      allEdges =
        Set.toList $
          Set.fromList $
            rawEdges
              <> [ (u, v)
                   | b <- bufs,
                     Just u <- [oibProd b],
                     v <- oibCons b,
                     u < v
                 ]
      exts = allLinearExts n allEdges
      scored = [(evalLinearExt n bufs extraVec o, o) | o <- exts]
      ((optPeak, optReuse), _) = minimumBy (comparing fst) scored
      bounds = computeNodePeakBounds n allEdges bufs extraVec
  -- 1. Betweenness lower bound is sound against every linear extension
  assert (npbGlobalLower bounds <= optPeak)
  -- 2. Birkhoff A* finds exact globally optimal peak memory
  case solveOrderIdealMinPeak 32768 True n allEdges bufs extraVec Nothing of
    Nothing -> annotate "OrderIdeal A* unexpectedly hit cap on n <= 7" >> failure
    Just res -> do
      let ord = oirOrder res
      -- Valid permutation of [0 .. n-1]
      sort ord === [0 .. n - 1]
      -- Respects all precedence edges
      let pos = IM.fromList (zip ord [0 :: Int ..])
      assert (all (\(u, v) -> (pos IM.! u) < (pos IM.! v)) allEdges)
      -- Matches exact brute-force peak memory to the byte!
      let (actualPk, actualRu) = evalLinearExt n bufs extraVec ord
      oirPeakBytes res === actualPk
      oirPeakBytes res === optPeak
      -- Reuse distance MUST match exact lexicographic optimum when peak is tied!
      oirReuseBytes res === actualRu
      actualRu === optReuse

-- | Edge-case & soundness regression tests for OrderIdeal:
-- duplicate consumer IDs must not double-free bytes; n=1 must honor maxStates
-- and mUpperBound; n=0 and n=65 handled cleanly.
hprop_order_ideal_edge_cases_and_dup_cons :: Property
hprop_order_ideal_edge_cases_and_dup_cons = withTests 40 . property $ do
  sz1 <- (* 64) <$> forAll (Gen.int (Range.linear 1 16))
  sz2 <- (* 64) <$> forAll (Gen.int (Range.linear 1 16))
  -- Duplicate consumer [1, 1] must behave identically to [1] (no double-free!)
  let bufsDup = [OIBuf 0 (Just 0) [1, 1] False sz1, OIBuf 1 (Just 1) [2] False sz2]
      bufsClean = [OIBuf 0 (Just 0) [1] False sz1, OIBuf 1 (Just 1) [2] False sz2]
      ex = VU.fromList [0, 0, 0]
  solveOrderIdealMinPeak 1024 True 3 [(0, 1), (1, 2)] bufsDup ex Nothing
    === solveOrderIdealMinPeak 1024 True 3 [(0, 1), (1, 2)] bufsClean ex Nothing
  -- n = 1 must respect maxStates <= 0 and mUpperBound
  let b1 = [OIBuf 0 (Just 0) [] True sz1]
  solveOrderIdealMinPeak 0 True 1 [] b1 (VU.singleton 0) Nothing === Nothing
  solveOrderIdealMinPeak 10 True 1 [] b1 (VU.singleton 0) (Just (sz1 - 1)) === Nothing
  assert (maybe False ((== sz1) . oirPeakBytes) (solveOrderIdealMinPeak 10 True 1 [] b1 (VU.singleton 0) (Just sz1)))
  -- n = 0 returns empty; n = 65 returns Nothing
  fmap oirOrder (solveOrderIdealMinPeak 10 True 0 [] [] VU.empty Nothing) === Just []
  solveOrderIdealMinPeak 10 True 65 [] [] (VU.replicate 65 0) Nothing === Nothing

--------------------------------------------------------------------------------
-- 2. Cospan Parallel & Series Decomposition Soundness
--------------------------------------------------------------------------------

hprop_cospan_parallel_and_series_soundness :: Property
hprop_cospan_parallel_and_series_soundness = withTests 60 . property $ do
  -- Construct a 2-branch graph sharing an input port 0, each branch a 2-layer
  -- barrier DAG of 28 interior nodes so both CSParallel and CSSeries fire.
  nPerHalf <- forAll (Gen.int (Range.linear 14 20))
  let makeChain base len =
        let ids = [base .. base + len - 1]
            es = (0, base) : zip ids (drop 1 ids)
         in (ids, es)
      (b1, e1) = makeChain 1 (2 * nPerHalf)
      (b2, e2) = makeChain (1 + 2 * nPerHalf) (2 * nPerHalf)
      allNodes = 0 : b1 <> b2
      allEdges = e1 <> e2
      dv =
        DagView
          { dvNodes = allNodes,
            dvEdges = allEdges,
            dvIsPort = (== 0),
            dvIsRoot = \v -> v == 2 * nPerHalf || v == 4 * nPerHalf,
            dvIsEffectful = const False,
            dvCoupleNodes = \_ _ -> False,
            dvEdgeCutSafe = \_ _ -> True,
            dvEdgeRepeatCutSafe = \_ _ -> True,
            dvNodeSepSafe = (/= 0),
            dvLayoutCard = const 1,
            dvEstRank = id,
            dvNodeSig = const 1,
            dvEdgeSig = \_ _ -> 1
          }
  -- Parallel split separates the two branches cleanly while sharing port 0
  let (sharedPorts, branches) = decomposeParallel dv
  sharedPorts === [0]
  length branches === 2
  let int1 = filter (/= 0) (head' branches)
      int2 = filter (/= 0) (branches !! 1)
  IS.null (IS.intersection (IS.fromList int1) (IS.fromList int2)) === True
  sort (int1 <> int2) === sort (b1 <> b2)
  -- Series split on branch 1 produces a valid balanced 1-separator with zero backward/bypass edges
  let dv1 =
        dv
          { dvNodes = 0 : b1,
            dvEdges = e1,
            dvIsRoot = (== 2 * nPerHalf)
          }
      cfg = defaultDecompConfig {dcMinSplitNodes = 20, dcMinBagSize = 6, dcEnableRepeat = False}
  case decomposeSeries cfg dv1 of
    Nothing -> annotate "Expected CSSeries 1-separator on chain" >> failure
    Just (sep, leftNs, rightNs) -> do
      length sep === 1
      let lInt = IS.fromList (filter (/= 0) leftNs)
          rInt = IS.difference (IS.fromList (filter (/= 0) rightNs)) (IS.fromList sep)
      -- Zero overlap between L and R \ S, and union covers all interior nodes
      IS.null (IS.intersection lInt rInt) === True
      IS.toAscList (IS.union lInt rInt) === sort b1
      -- Zero backward edges R -> L and zero bypass edges (L \ S) -> R
      assert (all (\(u, v) -> not (IS.member u rInt && IS.member v lInt)) e1)
      assert (all (\(u, v) -> not (IS.member u (IS.difference lInt (IS.fromList sep)) && IS.member v rInt)) e1)
  where
    head' (x : _) = x
    head' [] = error "empty"

--------------------------------------------------------------------------------
-- 3. Weisfeiler–Lehman Periodic Chain Quotient & Verified Isomorphism
--------------------------------------------------------------------------------

hprop_periodic_chain_wl_isomorphism :: Property
hprop_periodic_chain_wl_isomorphism = withTests 25 . property $ do
  mSteps <- forAll (Gen.int (Range.linear 6 12))
  -- Build a synthetic CG-like unrolled chain:
  --   Port 0 (input matrix A)
  --   Prefix: nodes 1, 2 (init x_0, r_0)
  --   Each step k in [0 .. mSteps - 1] (4 nodes per step: ap_k, alpha_k, x_{k+1}, r_{k+1}):
  --     ap_k reads port 0 and r_prev
  --     alpha_k reads ap_k and r_prev (pivot barrier!)
  --     x_next reads x_prev and alpha_k
  --     r_next reads r_prev, ap_k, alpha_k
  --   Suffix: final node reading x_last
  let stepBase k = 3 + 4 * k
      stepEdges k =
        let (xPrev, rPrev) = if k == 0 then (1, 2) else (stepBase (k - 1) + 2, stepBase (k - 1) + 3)
            ap = stepBase k
            al = stepBase k + 1
            xN = stepBase k + 2
            rN = stepBase k + 3
         in [(0, ap), (rPrev, ap), (ap, al), (rPrev, al), (xPrev, xN), (al, xN), (rPrev, rN), (ap, rN), (al, rN)]
      lastX = stepBase (mSteps - 1) + 2
      suffNode = 3 + 4 * mSteps
      allNodes = [0 .. suffNode]
      allEdges = [(0, 1), (0, 2)] <> concatMap stepEdges [0 .. mSteps - 1] <> [(lastX, suffNode)]
      sigOf v
        | v == 0 = 0
        | v == 1 = 10
        | v == 2 = 11
        | v == suffNode = 99
        | otherwise = 20 + ((v - 3) `mod` 4)
      dv =
        DagView
          { dvNodes = allNodes,
            dvEdges = allEdges,
            dvIsPort = (== 0),
            dvIsRoot = (== suffNode),
            dvIsEffectful = const False,
            dvCoupleNodes = \_ _ -> False,
            dvEdgeCutSafe = \_ _ -> True,
            dvEdgeRepeatCutSafe = \_ _ -> True,
            dvNodeSepSafe = (/= 0),
            dvLayoutCard = const 1,
            dvEstRank = id,
            dvNodeSig = sigOf,
            dvEdgeSig = \_ _ -> 1
          }
      cfg = defaultDecompConfig {dcMinSplitNodes = 20, dcMinRepeatCount = 4}
  case detectPeriodicChain cfg dv of
    Nothing -> annotate "Expected detectPeriodicChain to find unrolled chain" >> failure
    Just rSpec -> do
      assert (rsCount rSpec >= mSteps - 2)
      length (rsBlockMaps rSpec) === rsCount rSpec
      length (rsBlockNodes rSpec) === rsCount rSpec
      -- Verify every phi preserves node signatures and is a bijection
      mapM_
        ( \phi -> do
            let doms = IM.keys phi
                rngs = IM.elems phi
            length (Set.fromList rngs) === length doms
            assert (all (\u -> sigOf u == sigOf (phi IM.! u)) doms)
        )
        (rsBlockMaps rSpec)
  -- Also verify decomposeDag emits CSRepeat at top level
  case decomposeDag cfg dv of
    FixCospan (CSRepeat {}) -> success
    other -> annotate ("Expected top-level CSRepeat, got: " <> show other) >> failure

-- | Regression tests for GraphDecomp bugs:
-- 1. Last periodic block leaking a non-aligned node into Suffix MUST NOT be
--    accepted by buildVerifiedRepeat (would silently sever edges in restrictDag).
-- 2. Cyclic DagView MUST NOT crash decomposeSeries with IM.!.
-- 3. Effectful node ordering MUST compare topological position, not raw Int IDs.
hprop_graph_decomp_last_boundary_and_cycles :: Property
hprop_graph_decomp_last_boundary_and_cycles = withTests 20 . property $ do
  mSteps <- forAll (Gen.int (Range.linear 5 8))
  -- Build a periodic chain where the last block's intermediate `ap` ALSO has an edge into `suffNode`!
  let stepBase k = 3 + 4 * k
      stepEdges k =
        let (xPrev, rPrev) = if k == 0 then (1, 2) else (stepBase (k - 1) + 2, stepBase (k - 1) + 3)
            ap = stepBase k
            al = stepBase k + 1
            xN = stepBase k + 2
            rN = stepBase k + 3
         in [(0, ap), (rPrev, ap), (ap, al), (rPrev, al), (xPrev, xN), (al, xN), (rPrev, rN), (ap, rN), (al, rN)]
      lastX = stepBase (mSteps - 1) + 2
      lastAp = stepBase (mSteps - 1)
      suffNode = 3 + 4 * mSteps
      allNodes = [0 .. suffNode]
      allEdges = [(0, 1), (0, 2)] <> concatMap stepEdges [0 .. mSteps - 1] <> [(lastX, suffNode), (lastAp, suffNode)]
      sigOf v
        | v == 0 = 0
        | v == 1 = 10
        | v == 2 = 11
        | v == suffNode = 99
        | otherwise = 20 + ((v - 3) `mod` 4)
      dvLeak =
        DagView
          { dvNodes = allNodes,
            dvEdges = allEdges,
            dvIsPort = (== 0),
            dvIsRoot = (== suffNode),
            dvIsEffectful = const False,
            dvCoupleNodes = \_ _ -> False,
            dvEdgeCutSafe = \_ _ -> True,
            dvEdgeRepeatCutSafe = \_ _ -> True,
            dvNodeSepSafe = (/= 0),
            dvLayoutCard = const 1,
            dvEstRank = id,
            dvNodeSig = sigOf,
            dvEdgeSig = \_ _ -> 1
          }
      cfg = defaultDecompConfig {dcMinSplitNodes = 16, dcMinRepeatCount = 4}
  -- If detectPeriodicChain accepts a shorter run [kLo .. kHi] (excluding the leaking last step),
  -- every edge from B_{kHi} to Suffix MUST have its source in rsLastBoundary!
  case detectPeriodicChain cfg dvLeak of
    Nothing -> pure ()
    Just rSpec -> do
      let lastBlock = IS.fromList (last (rsBlockNodes rSpec))
          suffSet = IS.fromList (rsSuffixNodes rSpec)
          lastBSet = IS.fromList (rsLastBoundary rSpec)
          leaked = [u | (u, v) <- allEdges, IS.member u lastBlock, IS.member v suffSet, not (IS.member u lastBSet)]
      leaked === []
  -- Cyclic graph must return Nothing from decomposeSeries (never crash!)
  let cycNodes = [0 .. 25]
      cycEdges = [(0, 1)] <> [(i, i + 1) | i <- [1 .. 24]] <> [(10, 5)]
      dvCyc = dvLeak {dvNodes = cycNodes, dvEdges = cycEdges, dvIsRoot = (== 25)}
  decomposeSeries (cfg {dcMinSplitNodes = 10, dcMinBagSize = 4}) dvCyc === Nothing
  -- Permuted node IDs with effectful nodes: node 100 comes BEFORE node 5 topologically
  let permChain = [100, 99 .. 81] <> [5, 4 .. 1]
      permEdges = (0, 100) : zip permChain (drop 1 permChain)
      dvPerm =
        dvLeak
          { dvNodes = 0 : permChain,
            dvEdges = permEdges,
            dvIsRoot = (== 1),
            dvIsEffectful = \v -> v == 100 || v == 1,
            dvEstRank = const 0
          }
  assert (maybe False (const True) (decomposeSeries (cfg {dcMinSplitNodes = 16, dcMinBagSize = 6}) dvPerm))

--------------------------------------------------------------------------------
-- 4. End-to-End Phase-1 Periodic Chain Parity (Unrolled Iterative Loop)
--------------------------------------------------------------------------------

hprop_phase1_periodic_chain_parity :: Property
hprop_phase1_periodic_chain_parity = withTests 3 . property $ do
  -- 10-step unrolled iterative loop with scalar reduction barriers (> 60 nodes)
  let stepIter :: Tab (IxFin 16) (Expr Double) -> (Tab (IxFin 16) (Expr Double), Tab (IxFin 16) (Expr Double)) -> (Tab (IxFin 16) (Expr Double), Tab (IxFin 16) (Expr Double))
      stepIter a (x, r) =
        let ap = forIx (\i -> (a ! i) * (r ! i) + 0.1 * (r ! i))
            dotVal = sumIx @(IxFin 16) (\i -> (r ! i) * (ap ! i))
            denom = lit 1.0 + abs dotVal
            x' = forIx (\i -> (x ! i) + (r ! i) / denom)
            r' = forIx (\i -> (r ! i) - 0.05 * (ap ! i) / denom)
         in (x', r')
      prog :: Tab (IxFin 16) (Expr Double) -> Tab (IxFin 16) (Expr Double)
      prog a =
        let x0 = forIx (\i -> (a ! i) * 0.5)
            r0 = forIx (\i -> (a ! i) + 0.25)
            (xFin, _) = iterate (stepIter a) (x0, r0) !! 10
         in xFin
      rawN = buildNode (materialize (prog (inputTab @(IxFin 16) @Double "A")))
  forM_ [ILPTierFast, ILPTierBalanced, ILPTierAggressive] $ \tier -> do
    let ilpCfg = ilpConfigForTier (HWProfileCPU defaultCPUProfile) tier
    plan <- either (\e -> annotate e >> failure) pure (optimizeNodeILP ilpCfg defaultPlanConfig emptyDimEnv rawN)
    isUsedFallback (cpStats plan) === False
    case verifyClusterPlanTopo plan of
      Right _ -> pure ()
      Left err -> annotate ("Periodic chain topo error: " <> show err) >> failure
  where
    forM_ = flip mapM_

--------------------------------------------------------------------------------
-- 5. Big-M-Free Lazy Multicut Anchor Mutual Exclusion Soundness
--------------------------------------------------------------------------------

hprop_phase1_anchor_mutex_lazy_multicut :: Property
hprop_phase1_anchor_mutex_lazy_multicut = withTests 3 . property $ do
  -- Multiple same-domain conflicting anchors (2 NScans + 2 NScatters) sharing
  -- a common NFor producer and intermediate consumer on IxFin 32.
  let inp = inputTab @(IxFin 32) @Double "X"
      base = forIx @(IxFin 32) (\i -> (inp ! i) * 1.5 + 0.25)
      sc1 = scanIx (lit 0.0) base (\acc v -> acc + v)
      sc2 = scanIx (lit 1.0) base (\acc v -> acc * 0.5 + v)
      mid = forIx @(IxFin 32) (\i -> (sc1 ! i) + (sc2 ! i))
      st1 = scatterAdd @(IxFin 32) @(IxFin 32) (\i -> i) (\i -> mid ! i)
      st2 = scatterAdd @(IxFin 32) @(IxFin 32) (\i -> i) (\i -> (mid ! i) * 2.0)
      roots = [SomeRawNode (buildNode (materialize st1)), SomeRawNode (buildNode (materialize st2))]
  forM_ [defaultCPUILPConfig, defaultGPUILPConfig] $ \ilpCfg -> do
    plan <- either (\e -> annotate e >> failure) pure (optimizeMultiNodeILP ilpCfg defaultPlanConfig emptyDimEnv roots)
    isUsedFallback (cpStats plan) === False
    case verifyClusterPlanTopo plan of
      Right _ -> pure ()
      Left err -> annotate ("Anchor mutex topo error: " <> show err) >> failure
  where
    forM_ = flip mapM_

--------------------------------------------------------------------------------
-- 6. ScaleBench Schrodinger Regression: Row-Local 2D Complex FFT + Transpose
--------------------------------------------------------------------------------

hprop_phase1_row_local_zctr_no_fallback :: Property
hprop_phase1_row_local_zctr_no_fallback = withTests 2 . property $ do
  -- 2D complex double grid (16 x 1024 -> 16 KiB per row = half of 32 KiB
  -- defaultRowLocalBudget) with multi-stage row butterfly + transpose + row
  -- butterfly, exercising row-local budget cuts and zcTr mutual exclusion!
  let inp = inputTab @(IxProd (IxFin 16) (IxFin 1024)) @(Complex Double) "Psi"
      rowStep t =
        forIx @(IxProd (IxFin 16) (IxFin 1024)) $ \(IxPair r c) ->
          let a = t ! IxPair r c
              cFlip = IxOrd (lit 1023 - ixOrd c) :: IxExpr (IxFin 1024)
              b = t ! IxPair r cFlip
           in a + b * lit (0.5 :+ 0.25)
      tr2D t =
        forIx @(IxProd (IxFin 1024) (IxFin 16)) $ \(IxPair c r) ->
          t ! IxPair r c
      trBack t =
        forIx @(IxProd (IxFin 16) (IxFin 1024)) $ \(IxPair r c) ->
          t ! IxPair c r
      s1 = rowStep inp
      s2 = rowStep s1
      s3 = rowStep s2
      s4 = rowStep s3
      t1 = tr2D s4
      t2 = trBack t1
      s5 = rowStep t2
      rawN = buildNode (materialize s5)
  forM_
    [ ilpConfigForTier (HWProfileCPU defaultCPUProfile) ILPTierFast,
      ilpConfigForTier (HWProfileCPU defaultCPUProfile) ILPTierBalanced,
      ilpConfigForTier (HWProfileGPU a100Profile) ILPTierBalanced
    ]
    $ \ilpCfg -> do
      plan <- either (\e -> annotate e >> failure) pure (optimizeNodeILP ilpCfg defaultPlanConfig emptyDimEnv rawN)
      isUsedFallback (cpStats plan) === False
      case verifyClusterPlanTopo plan of
        Right _ -> pure ()
        Left err -> annotate ("Schrodinger 2D FFT topo error: " <> show err) >> failure
  where
    forM_ = flip mapM_
