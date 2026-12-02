{-# LANGUAGE OverloadedLabels #-}

-- | Small optic updates shared by semantic fact extractors.
module Occam.Frontend.Semantics.Facts (
    appendFactOps,
    appendFactSession,
    appendFactPreTx,
    appendFactPostTx,
    appendFactBarriers,
    replaceFactBarriers,
    defineOrBarrier,
) where

import Occam.Core.Semantics qualified as Core
import Optics.Core ((%~), (&), (.~))

-- | Append catalog operations after the operations already recorded.
appendFactOps :: [Core.CatalogOp] -> Core.SemanticFacts -> Core.SemanticFacts
appendFactOps ops facts = facts & #factOps %~ (++ ops)

-- | Append session effects after the effects already recorded.
appendFactSession :: [Core.SessionEffect] -> Core.SemanticFacts -> Core.SemanticFacts
appendFactSession effects facts = facts & #factSession %~ (++ effects)

-- | Append pre-transaction effects in execution order.
appendFactPreTx :: [Core.TxEffect] -> Core.SemanticFacts -> Core.SemanticFacts
appendFactPreTx effects facts = facts & #factPreTx %~ (++ effects)

-- | Append post-transaction effects in execution order.
appendFactPostTx :: [Core.TxEffect] -> Core.SemanticFacts -> Core.SemanticFacts
appendFactPostTx effects facts = facts & #factPostTx %~ (++ effects)

-- | Append conservatism barriers after the barriers already recorded.
appendFactBarriers :: [Core.ScopedBarrier] -> Core.SemanticFacts -> Core.SemanticFacts
appendFactBarriers barriers facts = facts & #factBarriers %~ (++ barriers)

-- | Replace conservatism barriers in a SemanticFacts record.
replaceFactBarriers :: [Core.ScopedBarrier] -> Core.SemanticFacts -> Core.SemanticFacts
replaceFactBarriers barriers facts = facts & #factBarriers .~ barriers

-- | Record a resolved definition, or conservatively fence an unresolved one.
defineOrBarrier ::
    Maybe Core.CatalogOp -> Core.ScopedBarrier -> Core.SemanticFacts -> Core.SemanticFacts
defineOrBarrier definition barrier =
    maybe (appendFactBarriers [barrier]) (appendFactOps . pure) definition
