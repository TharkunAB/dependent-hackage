{-# LANGUAGE OverloadedStrings         #-}
{-# LANGUAGE FlexibleInstances         #-}
{-# LANGUAGE GADTs                     #-}
{-# LANGUAGE NoMonomorphismRestriction #-}
{-# LANGUAGE RankNTypes                #-}
{-# LANGUAGE UndecidableInstances      #-}

{-# OPTIONS_GHC -Wno-incomplete-patterns #-} -- TODO(#1918): Only needed for GHC <9.0.1.
{-# OPTIONS_GHC -Wno-orphans #-}

module Language.Haskell.Liquid.GHC.TypeRep (
  showTy
  ) where

import           Language.Haskell.Liquid.GHC.Misc (showPpr)
import           Liquid.GHC.API as Ghc hiding (mkTyArg, showPpr, panic)
import           Language.Fixpoint.Types (symbol)

-- e368f3265b80aeb337fbac3f6a70ee54ab14edfd

instance Eq Type where
  t1 == t2 = eqType' t1 t2

eqType' :: Type -> Type -> Bool
eqType' (LitTy l1) (LitTy l2)
  = l1 == l2
eqType' (CoercionTy _c1) (CoercionTy _c2) = True
eqType'(CastTy t1 _c1) (CastTy t2 _c2) = eqType' t1 t2
eqType' (FunTy a1 ma1 m1 t11 t12) (FunTy a2 ma2 m2 t21 t22)
  = a1 == a2 && eqType' ma1 ma2 && eqType' m1 m2 && eqType' t11 t21 && eqType' t12 t22
eqType' (DepFunTy f1 x1 t1) (DepFunTy f2 x2 t2)
  = f1 == f2 && eqType' (varType x1) (varType x2) && eqType' t1 t2
eqType' (DepDictTy x1 t1) (DepDictTy x2 t2)
  = eqType' (varType x1) (varType x2) && eqType' t1 t2
eqType' (ForAllTy ma1 (Bndr v1 _) t1) (ForAllTy ma2 (Bndr v2 _) t2)
  = eqType' ma1 ma2 && eqType' t1 (substType v2 (TyVarTy v1) t2)
eqType' (ExistsTy f1 v1 t1) (ExistsTy f2 v2 t2)
  = f1 == f2 && eqType' t1 (substType v2 (TyVarTy v1) t2)
eqType' (TyVarTy v1) (TyVarTy v2)
  = v1 == v2
eqType' (TermVarTy x1) (TermVarTy x2)
  = x1 == x2
eqType' (TermAppTy f1 t1) (TermAppTy f2 t2)
  = f1 == f2 && eqType' t1 t2
eqType' (ClassAppTy s1 as1 b1 c1 d1) (ClassAppTy s2 as2 b2 c2 d2)
  = s1 == s2 && length as1 == length as2 && and (zipWith eqType' as1 as2) && eqType' b1 b2 && eqType' c1 c2 && eqType' d1 d2
eqType' (AppTy t11 t12) (AppTy t21 t22)
  = eqType' t11 t21 && eqType' t12 t22
eqType' (TyConApp c1 ts1) (TyConApp c2 ts2)
  = c1 == c2 && length ts1 == length ts2 && and (zipWith eqType' ts1 ts2)
eqType' _ _
  = False

showTy :: Type -> String
showTy (TyConApp c ts) = "(RApp   " ++ showPpr c ++ " " ++ sep' ", " (showTy <$> ts) ++ ")"
showTy (AppTy t1 t2)   = "(TAppTy " ++ (showTy t1 ++ " " ++ showTy t2) ++ ")"
showTy (TyVarTy v)   = "(RVar " ++ show (symbol v)  ++ ")"
showTy (TermVarTy x) = "(TermVar " ++ show (symbol x) ++ ")"
showTy (TermAppTy f t) = "(TermApp " ++ show (symbol f) ++ " " ++ showTy t ++ ")"
showTy (ClassAppTy s as b c d) = "(ClassApp " ++ show (symbol s) ++ " " ++ sep' ", " (showTy <$> (as ++ [b, c, d])) ++ ")"
showTy (ForAllTy _ (Bndr v _) t)  = "ForAllTy " ++ show (symbol v) ++ ". (" ++  showTy t ++ ")"
showTy (ExistsTy _ v t) = "ExistsTy " ++ show (symbol v) ++ ". (" ++ showTy t ++ ")"
showTy (FunTy af _ma _m1 t1 t2) = "FunTy " ++ showPpr af ++ " " ++ showTy t1 ++ ". (" ++  showTy t2 ++ ")"
showTy (DepFunTy _ x t2) = "DepFunTy " ++ show (symbol x) ++ ":" ++ showTy (varType x) ++ ". (" ++ showTy t2 ++ ")"
showTy (DepDictTy x t2) = "DepDictTy " ++ show (symbol x) ++ ":" ++ showTy (varType x) ++ ". (" ++ showTy t2 ++ ")"
showTy (CastTy _ _)    = "CastTy"
showTy (CoercionTy _)  = "CoercionTy"
showTy (LitTy _)       = "LitTy"

sep' :: String -> [String] -> String
sep' _ [x] = x
sep' _ []  = []
sep' s (x:xs) = x ++ s ++ sep' s xs



-------------------------------------------------------------------------------
-- | GHC Type Substitutions ---------------------------------------------------
-------------------------------------------------------------------------------

substType :: TyVar -> Type -> Type -> Type
substType x tx (TyConApp c ts)
  = TyConApp c (substType x tx <$> ts)
substType x tx (AppTy t1 t2)
  = AppTy (substType x tx t1) (substType x tx t2)
substType x tx (TyVarTy y)
  | symbol x == symbol y
  = tx
  | otherwise
  = TyVarTy y
substType _ _ (TermVarTy v)
  = TermVarTy v
substType x tx (TermAppTy f t)
  = TermAppTy f (substType x tx t)
substType x tx (ClassAppTy s as b c d)
  = ClassAppTy s (substType x tx <$> as) (substType x tx b) (substType x tx c) (substType x tx d)
substType x tx (FunTy aaf ma m t1 t2)
  = FunTy aaf (substType x tx ma) (substType x tx m) (substType x tx t1) (substType x tx t2)
substType x tx (DepFunTy flag b t2)
  = DepFunTy flag (setVarType b (substType x tx (varType b))) (substType x tx t2)
substType x tx (DepDictTy b t2)
  = DepDictTy (setVarType b (substType x tx (varType b))) (substType x tx t2)
substType x tx f@(ForAllTy ma b@(Bndr y _) t)
  | symbol x == symbol y
  = ForAllTy (substType x tx ma) b t
  | otherwise
  = ForAllTy (substType x tx ma) b (substType x tx t)
substType x tx f@(ExistsTy flag y t)
  | symbol x == symbol y
  = f
  | otherwise
  = ExistsTy flag y (substType x tx t)
substType x tx (CastTy t c)
  = let ss = extendSubstInScopeSet (zipTvSubst [x] [tx]) (tyCoVarsOfCo c)
     in CastTy (substType x tx t) (substCo ss c)
substType x tx (CoercionTy c)
  = let ss = extendSubstInScopeSet (zipTvSubst [x] [tx]) (tyCoVarsOfCo c)
     in CoercionTy $ substCo ss c
substType _ _  (LitTy l)
  = LitTy l

