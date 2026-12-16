-- | Comprehensive Hedgehog property test suite for @Janus.Tensor@ optimization
-- passes: CSE, code lifting (LICM, contraction lifting, lowering hoisting,
-- iterate splitting, and @Janus.CSE.SyncOpt@), fusion, clustering/virtual
-- fusion, and scheduling/packing/rematerialization.
module Test.Janus.Tensor.OptProps
  ( test_tensor_opt_props,
  )
where

import Test.Janus.Tensor.OptProps.CSEAndLifting (cseAndLiftingTests)
import Test.Janus.Tensor.OptProps.Clustering (clusteringTests)
import Test.Janus.Tensor.OptProps.Fusion (fusionTests)
import Test.Janus.Tensor.OptProps.Scheduling (schedulingTests)
import Test.Tasty (TestTree, testGroup)

test_tensor_opt_props :: TestTree
test_tensor_opt_props =
  testGroup
    "Janus.Tensor.OptProps"
    [ cseAndLiftingTests,
      fusionTests,
      clusteringTests,
      schedulingTests
    ]
