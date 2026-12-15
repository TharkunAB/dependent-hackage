{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ViewPatterns #-}

-- | Type signature declarations.
module Ormolu.Printer.Meat.Declaration.Signature
  ( p_sigDecl,
    p_typeAscription,
    p_activation,
    p_standaloneKindSig,
    deconstructExprFromSpecSigE,
  )
where

import Control.Monad
import Data.Maybe (isJust, maybeToList)
import GHC.Data.BooleanFormula
import GHC.Hs
import GHC.Stack (HasCallStack)
import GHC.Types.Basic
import GHC.Types.Fixity
import GHC.Types.Name.Occurrence (isTcClsNameSpace, occNameSpace)
import GHC.Types.Name.Reader
import GHC.Types.SourceText
import GHC.Types.SrcLoc
import GHC.Types.Var (Specificity (..))
import Language.Haskell.Syntax.Binds.InlinePragma (Activation, ActivationX (..), InlinePragma (..), InlineSpec (..), RuleMatchInfo (..))
import Ormolu.Printer.Combinators
import Ormolu.Printer.Meat.Common
import Ormolu.Printer.Meat.Declaration.Rule
import Ormolu.Printer.Meat.Declaration.Type (p_synDecl)
import Ormolu.Printer.Meat.Declaration.Value (p_hsExpr)
import Ormolu.Printer.Meat.Type
import Ormolu.Utils

typeSigAnn :: XTypeSig GhcPs -> (AnnSig, [LHsModifier GhcPs])
#ifdef FOURMOLU_GACODTS
typeSigAnn = id
#else
typeSigAnn ann = (ann, [])
#endif

p_sigDecl :: Sig GhcPs -> R ()
p_sigDecl (TypeSig (typeSigAnn -> (AnnSig _ fixityTag _, [])) _ [tc] hswc)
  | isTcClsNameSpace (occNameSpace (rdrNameOcc (unLoc tc))),
    L _ (HsSig _ outer rhs) <- hswc_body hswc =
      let fixity = if isJust fixityTag then Infix else Prefix
          tvbs =
            [ L bl (HsTvb xb bvis bvar bkind)
            | L bl (HsTvb xb spec bvar bkind) <- hsOuterExplicitBndrs outer,
              let bvis = case spec of
                    SpecifiedSpec -> HsBndrRequired NoExtField
                    InferredSpec -> HsBndrInvisible noAnn
            ]
       in p_synDecl tc fixity (mkHsQTvs tvbs) rhs
p_sigDecl (TypeSig (typeSigAnn -> (_, modes)) mods names hswc) = do
  unless (null mods) $ do
    p_hsModifiers (located' p_hsType) mods
    space
  p_typeSig True names modes (hswc_body hswc)
p_sigDecl (PatSynSig _ names sigType) = p_patSynSig names sigType
p_sigDecl (ClassOpSig _ def names sigType) = p_classOpSig def names sigType
p_sigDecl (FixSig _ sig) = p_fixSig sig
p_sigDecl (InlineSig _ name inlinePragma) = p_inlineSig name inlinePragma
p_sigDecl (SpecSig _ name ts inlinePragma) =
  p_specSig Nothing (noLocA $ HsVar NoExtField name) ts inlinePragma
p_sigDecl (SpecSigE _ ruleBndrs expr inlinePragma) = p_specSigE ruleBndrs expr inlinePragma
p_sigDecl (SpecInstSig _ sigType) = p_specInstSig sigType
p_sigDecl (MinimalSig _ booleanFormula) = p_minimalSig booleanFormula
p_sigDecl (CompleteMatchSig _ cs ty) = p_completeSig cs ty
#ifdef FOURMOLU_GACODTS
p_sigDecl (TerminatingSig _ name) = pragma "TERMINATING" (inci (p_rdrName name))
p_sigDecl (TotalSig _ name) = pragma "TOTAL" (inci (p_rdrName name))
p_sigDecl (PartialSig _ name) = pragma "PARTIAL" (inci (p_rdrName name))
p_sigDecl (CoinductiveSig _ name) = pragma "COINDUCTIVE" (inci (p_rdrName name))
p_sigDecl (TrustedSig _ name) = pragma "TRUSTED" (inci (p_rdrName name))
p_sigDecl (ProgrammaticSig _ name) = pragma "PROGRAMMATIC" (inci (p_rdrName name))
#endif
p_sigDecl (SCCFunSig _ name literal) = p_sccSig name literal

p_typeSig ::
  -- | Should the tail of the names be indented
  Bool ->
  -- | Names (before @::@)
  [LocatedN RdrName] ->
  -- | Declaration modes written after @::@
  [LHsModifier GhcPs] ->
  -- | Type
  LHsSigType GhcPs ->
  R ()
p_typeSig _ [] _ _ = return () -- should not happen though
p_typeSig indentTail (n : ns) modes sigType = do
  p_rdrName n
  if null ns
    then p_typeAscriptionWithModes modes sigType
    else inciIf indentTail $ do
      commaDel
      sep commaDel p_rdrName ns
      p_typeAscriptionWithModes modes sigType

p_typeAscription ::
  LHsSigType GhcPs ->
  R ()
p_typeAscription = p_typeAscriptionWithModes []

p_typeAscriptionWithModes ::
  [LHsModifier GhcPs] ->
  LHsSigType GhcPs ->
  R ()
p_typeAscriptionWithModes modes lsigType =
  inci $ p_hsTypeAnnotationWithModes modes (hsSigTypeToType <$> lsigType)

p_patSynSig ::
  [LocatedN RdrName] ->
  LHsSigType GhcPs ->
  R ()
p_patSynSig names sigType = do
  txt "pattern"
  let body = p_typeSig False names [] sigType
  if length names > 1
    then breakpoint >> inci body
    else space >> body

p_classOpSig ::
  -- | Whether this is a \"default\" signature
  Bool ->
  -- | Names (before @::@)
  [LocatedN RdrName] ->
  -- | Type
  LHsSigType GhcPs ->
  R ()
p_classOpSig def names sigType = do
  when def (txt "default" >> space)
  p_typeSig True names [] sigType

p_fixSig ::
  FixitySig GhcPs ->
  R ()
p_fixSig = \case
  FixitySig _ namespace names (Fixity n dir) -> do
    txt $ case dir of
      InfixL -> "infixl"
      InfixR -> "infixr"
      InfixN -> "infix"
    space
    atom n
    space
    p_namespaceSpec namespace
    sitcc $ sep commaDel p_rdrName names

p_inlineSig ::
  -- | Name
  LocatedN RdrName ->
  -- | Inline pragma specification
  InlinePragma GhcPs ->
  R ()
p_inlineSig name InlinePragma {..} = pragmaBraces $ do
  p_inlineSpec inl_inline
  space
  case inl_rule of
    ConLike -> txt "CONLIKE"
    FunLike -> return ()
  space
  when (inl_act /= NeverActive) $ p_activation inl_act
  space
  p_rdrName name

p_specSig ::
  -- | Rule binders
  Maybe (RuleBndrs GhcPs) ->
  -- | Expression to specialize
  LHsExpr GhcPs ->
  -- | The types to specialize to
  [LHsSigType GhcPs] ->
  -- | For specialize inline
  InlinePragma GhcPs ->
  R ()
p_specSig mRuleBndrs specExpr ts InlinePragma {..} = pragmaBraces $ do
  txt "SPECIALIZE"
  space
  p_inlineSpec inl_inline
  space
  case (inl_inline, inl_act) of
    (NoInline, NeverActive) -> return ()
    _ -> p_activation inl_act
  inci $ do
    space
    forM_ mRuleBndrs $ \ruleBndrs -> do
      p_ruleBndrs ruleBndrs
      space
    located specExpr p_hsExpr
    case ts of
      [] -> pure ()
      _ -> do
        space
        token'dcolon
        breakpoint
        sep commaDel (located' p_hsSigType) ts

p_specSigE ::
  -- | Rule binders
  RuleBndrs GhcPs ->
  -- | Expression to specialize
  LHsExpr GhcPs ->
  -- | For specialize inline
  InlinePragma GhcPs ->
  R ()
p_specSigE ruleBndrs expr =
  p_specSig (Just ruleBndrs) specExpr (maybeToList sigTy)
  where
    (_, specExpr, sigTy) = deconstructExprFromSpecSigE expr

-- | The 'LHsExpr' in a 'SpecSigE' can only be of a very specific form,
-- namely a variable applied to value/type-level arguments, optionally with a
-- type signature.
--
-- https://github.com/ghc-proposals/ghc-proposals/blob/e2c683698323cec3e33625369ae2b5f585387c70/proposals/0493-specialise-expressions.rst#2proposed-change-specification
deconstructExprFromSpecSigE ::
  (HasCallStack) =>
  LHsExpr GhcPs ->
  (LocatedN RdrName, LHsExpr GhcPs, Maybe (LHsSigType GhcPs))
deconstructExprFromSpecSigE = \case
  L _ (ExprWithTySig _ e HsWC {hswc_body}) ->
    (findVar e, e, Just hswc_body)
  e -> (findVar e, e, Nothing)
  where
    findVar :: LHsExpr GhcPs -> LocatedN RdrName
    findVar = \case
      L _ (HsVar _ name) -> name
      L _ (HsApp _ e _) -> findVar e
      L _ (HsAppType _ e _) -> findVar e
      _ -> error "unreachble"

p_inlineSpec :: InlineSpec -> R ()
p_inlineSpec = \case
  Inline -> txt "INLINE"
  Inlinable -> txt "INLINEABLE"
  NoInline -> txt "NOINLINE"
  Opaque -> txt "OPAQUE"
  NoUserInlinePrag -> return ()

p_activation :: Activation GhcPs -> R ()
p_activation = \case
  NeverActive -> txt "[~]"
  AlwaysActive -> return ()
  ActiveBefore n -> do
    txt "[~"
    atom n
    txt "]"
  ActiveAfter n -> do
    txt "["
    atom n
    txt "]"

p_specInstSig :: LHsSigType GhcPs -> R ()
p_specInstSig sigType =
  pragma "SPECIALIZE instance" . inci $
    located sigType p_hsSigType

p_minimalSig ::
  -- | Boolean formula
  LBooleanFormula GhcPs ->
  R ()
p_minimalSig =
  located' $ \booleanFormula ->
    pragma "MINIMAL" (inci $ p_booleanFormula booleanFormula)

p_booleanFormula ::
  -- | Boolean formula
  BooleanFormula GhcPs ->
  R ()
p_booleanFormula = \case
  Var _ name -> p_rdrName name
  And _ xs ->
    sitcc $
      sep
        commaDel
        (located' p_booleanFormula)
        xs
  Or _ xs ->
    sitcc $
      sep
        (breakpoint >> txt "|" >> space)
        (located' p_booleanFormula)
        xs
  Parens _ l -> located l (parens N . p_booleanFormula)

p_completeSig ::
  -- | Constructors\/patterns
  [LIdP GhcPs] ->
  -- | Type
  Maybe (LocatedN RdrName) ->
  R ()
p_completeSig cs mty =
  switchLayout (getLocA <$> cs) $
    pragma "COMPLETE" . inci $ do
      sep commaDel p_rdrName cs
      forM_ mty $ \ty -> do
        space
        token'dcolon
        breakpoint
        inci (p_rdrName ty)

p_sccSig :: LocatedN RdrName -> Maybe (XRec GhcPs (StringLiteral GhcPs)) -> R ()
p_sccSig loc literal = pragma "SCC" . inci $ do
  p_rdrName loc
  forM_ literal $ \x -> do
    breakpoint
    atom x

p_standaloneKindSig :: StandaloneKindSig GhcPs -> R ()
p_standaloneKindSig (StandaloneKindSig _ name sigTy) = do
  txt "type"
  inci $ do
    space
    p_rdrName name
    p_hsTypeAnnotation (hsSigTypeToType <$> sigTy)
