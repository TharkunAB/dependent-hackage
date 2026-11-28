-- | This module contains definitions that change between different versions
-- of the GHC API. It helps encapsulating differences between branches of LH
-- that could support different versions of GHC.
module Liquid.GHC.API.Compat (
    UniqueId
  , toUniqueId

  , foldableModule
  , realModule

  , mkHsTyConApp
  , mkHsOverLit
  ) where

import Data.Word (Word64)
import GHC.Builtin.Modules (mkGhcInternalModule)
import GHC.Data.FastString (fsLit)
import GHC (Module)
import GHC.Hs

----------------------
-- Uniques
----------------------

type UniqueId = Word64

toUniqueId :: Word64 -> UniqueId
toUniqueId = id


----------------------
-- Built-in modules
----------------------

foldableModule, realModule :: Module

foldableModule = mkGhcInternalModule (fsLit "GHC.Internal.Data.Foldable")
realModule = mkGhcInternalModule (fsLit "GHC.Internal.Real")


----------------------
-- AST differences
----------------------

mkHsTyConApp ::  IdP GhcPs -> [LHsType GhcPs] -> LHsType GhcPs
mkHsTyConApp tyconId tyargs = nlHsTyConApp NotPromoted Prefix tyconId (map (HsValArg noExtField) tyargs)

mkHsOverLit :: HsOverLit GhcPs -> HsExpr GhcPs
mkHsOverLit = HsOverLit noExtField
