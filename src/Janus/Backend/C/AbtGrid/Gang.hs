{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE MonoLocalBinds #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -O0 -Wno-orphans #-}

-- | Optimal non-splitting SIMD gang dispatch ('Janus.SPMD.Gang.CmdOptimalGang')
-- for @('AbtGridT' m e, 'AbtGridE' e)@, isolated in a @-O0@ module for fast
-- compilation.
module Janus.Backend.C.AbtGrid.Gang () where

import Janus.Backend.C.AbtGrid.Instances ()
import Janus.Backend.C.AbtGrid.Types (abtGridReaderSpec)
import Janus.Control.Reader.TH (deriveJanusReaderGang)

deriveJanusReaderGang abtGridReaderSpec
