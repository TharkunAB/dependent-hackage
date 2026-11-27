{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RecordWildCards #-}

-- | Rendering of modules.
module Ormolu.Printer.Meat.Module
  ( p_hsModule,
  )
where

import Control.Monad
import Data.Choice (pattern Isn't, pattern With)
import Data.Choice qualified as Choice
import Data.Generics.Schemes (listify)
import Data.Maybe (fromMaybe)
import GHC.Hs hiding (comment)
import GHC.LanguageExtensions (Extension (ImplicitPrelude))
import GHC.Parser.Annotation (EpToken (..), getEpTokenSrcSpan, noAnnSrcSpan)
import GHC.Types.SrcLoc
import Language.Haskell.Syntax.Module.Name (HsModuleName)
import Ormolu.Config
import Ormolu.Imports (normalizeImports)
import Ormolu.Imports.Grouping (GroupImportsOpts (..))
import Ormolu.Parser.CommentStream
import Ormolu.Parser.Pragma
import Ormolu.Printer.Combinators
import Ormolu.Printer.Comments
import Ormolu.Printer.Meat.Common
import Ormolu.Printer.Meat.Declaration
import Ormolu.Printer.Meat.Declaration.Warning
import Ormolu.Printer.Meat.ImportExport
import Ormolu.Printer.Meat.Pragma

-- | Render a module-like entity (either a regular module or a Backpack
-- signature).
p_hsModule ::
  -- | Stack header
  Maybe LComment ->
  -- | Pragmas and the associated comments
  [([LComment], Pragma)] ->
  -- | AST to print
  HsModule GhcPs ->
  R ()
p_hsModule mstackHeader pragmas hsmod@HsModule {..} = do
  let XModulePs {..} = hsmodExt
      AnnsModule {am_exports = (openParen, closeParen, _)} = anns hsmodAnn
      exportsSpan = combineSrcSpans (getEpTokenSrcSpan openParen) (getEpTokenSrcSpan closeParen)
      deprecSpan = maybe [] (pure . getLocA) hsmodDeprecMessage
      exportSpans = maybe [] (const [exportsSpan | isGoodSrcSpan exportsSpan]) hsmodExports
  switchLayout (deprecSpan <> exportSpans) $
    enterMultilineLayoutIfContainsDocEntries (fromMaybe [] hsmodExports) $ do
      forM_ mstackHeader $ \(L spn comment) -> do
        spitCommentNow SlotFloating spn comment
        newline
      newline
      p_pragmas pragmas
      newline
      mapM_ (p_hsModuleHeader hsmod) hsmodName
      newline
      importGroups <- normalizeImportsR hsmodImports
      forM_ importGroups $ \importGroup -> do
        -- The newline goes here rather than at the end of 'p_hsmodImport' so
        -- that a comment trailing an import is emitted while the printer is
        -- still on the import's line.
        forM_ importGroup $ \x -> do
          located' p_hsmodImport x
          newline
        newline
      declNewline
      switchLayout (getLocA <$> hsmodDecls) $ do
        preserveSpacing <- getPrinterOpt poRespectful
        (if preserveSpacing then p_hsDeclsRespectGrouping else p_hsDecls) Free hsmodDecls
        newline
        spitRemainingComments
  where
    normalizeImportsR imports = do
      implicitPrelude <- Choice.fromBool <$> isExtensionEnabled ImplicitPrelude
      respectful <- getPrinterOpt poRespectful
      localModules <- getLocalModules
      importGrouping <- getPrinterOpt poImportGrouping
      pure $
        normalizeImports
          GroupImportsOpts
            { grouping = importGrouping,
              respectful,
              allComments = listify (const True) hsmod
            }
          localModules
          implicitPrelude
          imports

p_hsModuleHeader :: HsModule GhcPs -> LocatedA HsModuleName -> R ()
p_hsModuleHeader HsModule {hsmodExt = XModulePs {..}, ..} moduleName = do
  located moduleName $ \name -> do
    poHStyle <-
      getPrinterOpt poHaddockStyleModule >>= \case
        PrintStyleInherit -> getPrinterOpt poHaddockStyle
        PrintStyleOverride style -> pure style
    forM_ hsmodHaddockModHeader (p_hsDocWith poHStyle Pipe (With #endNewline) (Isn't #mayShareLine))
    p_hsmodName name

  forM_ hsmodDeprecMessage $ \w -> do
    breakpoint
    located' p_warningTxt w

  isRespectful <- getPrinterOpt poRespectful
  isDiffFriendly <- (== ImportExportDiffFriendly) <$> getPrinterOpt poImportExportStyle
  let breakpointBeforeExportList =
        case (hsmodDeprecMessage, hsmodExports) of
          _ | not isDiffFriendly -> breakpoint
          (Nothing, _) -> space
          (Just _, Just _) | isGoodSrcSpan exportsSpan, (not . isOneLineSpan) exportsSpan -> space
          _ -> breakpoint
      breakpointBeforeWhere
        | not isRespectful = breakpointBeforeExportList
        | isOnSameLine am_mod am_where || isOnSameLine am_sig am_where = space
        | Just closeParen <- mCloseParen, isOnSameLine closeParen am_where = space
        | otherwise = newline

  case hsmodExports of
    Nothing -> return ()
    Just exports -> do
      breakpointBeforeExportList
      located (L (noAnnSrcSpan exportsSpan :: SrcSpanAnnA) exports) $ \es -> do
        when (null es) $ locatedEmpty exportsSpan
        inci (p_hsmodExports es)

  breakpointBeforeWhere
  txt "where"
  newline
  where
    AnnsModule {am_sig, am_mod, am_where, am_exports = (openParen, closeParen, _)} = anns hsmodAnn
    exportsSpan = combineSrcSpans (getEpTokenSrcSpan openParen) (getEpTokenSrcSpan closeParen)
    mCloseParen = closeParen <$ hsmodExports
    isOnSameLine (EpTok token1) (EpTok token2)
      | RealSrcSpan loc1 _ <- locA token1,
        RealSrcSpan loc2 _ <- locA token2 =
          srcSpanEndLine loc1 == srcSpanStartLine loc2
    isOnSameLine _ _ = False
