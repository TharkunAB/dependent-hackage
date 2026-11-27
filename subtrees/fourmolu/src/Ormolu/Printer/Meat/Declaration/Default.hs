{-# LANGUAGE OverloadedStrings #-}

module Ormolu.Printer.Meat.Declaration.Default
  ( p_defaultDecl,
  )
where

import Control.Monad (unless)
import GHC.Data.Maybe (whenIsJust)
import GHC.Hs
import Ormolu.Printer.Combinators
import Ormolu.Printer.Meat.Common
import Ormolu.Printer.Meat.Type

p_defaultDecl :: DefaultDecl GhcPs -> R ()
p_defaultDecl (DefaultDecl _ mods mclass ts) = do
  unless (null mods) $ do
    p_hsModifiers (located' p_hsType) mods
    space
  txt "default"
  whenIsJust mclass $ \c -> do
    breakpoint
    p_rdrName c
  breakpoint
  inci . parens N $
    sep commaDel (sitcc . located' p_hsType) ts
