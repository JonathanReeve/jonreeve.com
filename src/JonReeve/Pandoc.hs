{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE Rank2Types #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE NoImplicitPrelude #-}

-- | Helpers for working with Pandoc documents
-- This is adapted from the module in Rib, with only
-- minor changes, to enable new Pandoc extensions.
module JonReeve.Pandoc
  ( -- * Parsing
    parse,
    parsePure,

    -- * Rendering
    render,
    renderPandocInlines,

    -- * Extracting information
    extractMeta,
    isDraftDoc,
    hasCharts,
    getH1,
    getToC,
    getFirstImg,

    -- * Re-exports
    Pandoc,
    module Text.Pandoc.Readers,
  )
where

import Control.Monad.Except (MonadError, liftEither, runExcept)
import Data.Aeson
import Data.Text (isInfixOf, splitOn)
import Data.Text qualified as T
import Data.Text.Lazy qualified as LT
import Lucid (HtmlT, aside_, class_, div_, figcaption_, figure_, p_, renderText, toHtmlRaw)
import Lucid.Base (makeAttribute)
import Relude
import Text.Pandoc
import Text.Pandoc.Readers qualified
import Text.Pandoc.Shared (stringify)
import Text.Pandoc.Walk (query, walk)
import Text.Pandoc.Writers.Shared (toTableOfContents)

-- | Pure version of `parse`
parsePure ::
  (ReaderOptions -> Text -> PandocPure Pandoc) ->
  Text ->
  Pandoc
parsePure textReader s =
  either (error . show) id $
    runExcept $ do
      runPure' $ textReader readerSettings s

-- | Parse a lightweight markup language using Pandoc
parse ::
  -- | The pandoc text reader function to use, eg: `readMarkdown`
  (ReaderOptions -> Text -> PandocIO Pandoc) ->
  FilePath ->
  IO Pandoc
parse textReader f =
  either fail pure =<< do
    content <- readFileText f
    fmap (first show) $
      runExceptT $ do
        runIO' $ textReader readerSettings content

-- | Render a Pandoc document to HTML
render :: Monad m => Pandoc -> HtmlT m ()
render doc =
  either error id $
    first show $
      runExcept $ do
        runPure' $ toHtmlRaw <$> writeHtml5String writerSettings (expandCustomBlocks doc)

-- | Check whether a Pandoc document is marked as a draft via Org directive
-- (@#+DRAFT: true@) or YAML metadata (@draft: true@).
isDraftDoc :: Pandoc -> Bool
isDraftDoc (Pandoc meta bs) =
  metaDraft || orgDirectiveDraft
  where
    metaDraft = case lookupMeta "draft" meta of
      Just (MetaBool True) -> True
      Just (MetaString s) -> isTruthy s
      Just (MetaInlines is) -> isTruthy (stringify is)
      _ -> False
    orgDirectiveDraft =
      getAny $
        flip query bs $ \case
          RawBlock (Format "org") raw ->
            Any $ any isDraftLine (T.lines raw)
          _ -> Any False
    isDraftLine line =
      case T.stripPrefix "#+draft:" (T.toLower (T.strip line)) of
        Just rest -> isTruthy rest
        Nothing -> False
    isTruthy s = T.toLower (T.strip s) `elem` ["true", "yes", "t", "1"]

-- | Check whether a Pandoc document contains any @#+begin_chart@ blocks.
hasCharts :: Pandoc -> Bool
hasCharts (Pandoc _ bs) =
  getAny $
    flip query bs $ \case
      Div (_, classes, _) _ -> Any ("chart" `elem` classes)
      _ -> Any False

-- | Expand custom Org blocks (@#+begin_chart@, @#+begin_infobox@) into
-- Lucid-rendered semantic HTML elements.
expandCustomBlocks :: Pandoc -> Pandoc
expandCustomBlocks = walk transformBlock
  where
    transformBlock :: Block -> Block
    transformBlock (Div (_, classes, _) (firstBlk : restBlks))
      | "chart" `elem` classes =
          let (chartUrl, captionBlks) = splitChartBlock firstBlk restBlks
              figureHtml =
                LT.toStrict $
                  renderText $
                    figure_ [class_ "interactive-chart"] $ do
                      div_
                        [ class_ "plotly-chart",
                          makeAttribute "data-chart-src" chartUrl
                        ]
                        $ p_ [class_ "chart-loading"] "Loading interactive chart…"
                      unless (null captionBlks) $
                        figcaption_ [] $
                          render (Pandoc mempty captionBlks)
           in RawBlock (Format "html") figureHtml
    transformBlock (Div (_, classes, _) innerBlks)
      | "infobox" `elem` classes =
          let boxHtml =
                LT.toStrict $
                  renderText $
                    aside_ [class_ "info-box"] $
                      render (Pandoc mempty innerBlks)
           in RawBlock (Format "html") boxHtml
    transformBlock b = b

    splitChartBlock :: Block -> [Block] -> (Text, [Block])
    splitChartBlock (Para inlines) restBlks =
      let (urlInlines, afterBreak) = break isBreak inlines
          capInlines = dropWhile isBreakOrSpace afterBreak
          extraCap = [Para capInlines | not (null capInlines)]
       in (T.strip (stringify urlInlines), extraCap <> restBlks)
    splitChartBlock blk restBlks =
      (T.strip (stringify blk), restBlks)

    isBreak :: Inline -> Bool
    isBreak SoftBreak = True
    isBreak LineBreak = True
    isBreak _ = False

    isBreakOrSpace :: Inline -> Bool
    isBreakOrSpace SoftBreak = True
    isBreakOrSpace LineBreak = True
    isBreakOrSpace Space = True
    isBreakOrSpace _ = False

-- | Extract the Pandoc metadata as JSON value
extractMeta :: Pandoc -> Maybe (Either Text Value)
extractMeta (Pandoc meta _) = flattenMeta meta

runPure' :: MonadError PandocError m => PandocPure a -> m a
runPure' = liftEither . runPure

runIO' :: (MonadError PandocError m, MonadIO m) => PandocIO a -> m a
runIO' = liftEither <=< liftIO . runIO

-- | Render a list of Pandoc `Text.Pandoc.Inline` values as Lucid HTML
--
-- Useful when working with `Text.Pandoc.Meta` values from the document metadata.
renderPandocInlines :: (Monad m, PandocMonad Identity) => [Inline] -> HtmlT m ()
renderPandocInlines =
  renderPandocBlocks . pure . Plain

renderPandocBlocks :: (Monad m, PandocMonad Identity) => [Block] -> HtmlT m ()
renderPandocBlocks =
  toHtmlRaw . render . Pandoc mempty

-- | Get the top-level heading as Lucid HTML
getH1 :: (Monad m, PandocMonad Identity) => Pandoc -> Maybe (HtmlT m ())
getH1 (Pandoc _ bs) = fmap renderPandocInlines $
  flip query bs $ \case
    Header 1 _ xs -> Just xs
    _ -> Nothing

-- | Get the document table of contents
getToC :: (Monad m, PandocMonad Identity) => Pandoc -> HtmlT m ()
getToC (Pandoc _ bs) = renderPandocBlocks [toc]
  where
    toc = toTableOfContents writerSettings bs

-- | Get the first image in the document if one exists
getFirstImg ::
  Pandoc ->
  -- | Relative URL path to the image
  Maybe Text
getFirstImg (Pandoc _ bs) = listToMaybe $
  flip query bs $ \case
    Image _ _ (url, _) -> [toText url]
    _ -> []

exts :: Extensions
exts =
  extensionsFromList
    [ Ext_yaml_metadata_block,
      Ext_fenced_code_attributes,
      Ext_auto_identifiers,
      Ext_smart,
      Ext_implicit_figures,
      Ext_footnotes,
      Ext_citations,
      Ext_table_captions,
      Ext_fenced_code_blocks,
      Ext_fenced_code_attributes,
      Ext_auto_identifiers
    ]

readerSettings :: ReaderOptions
readerSettings = def {readerExtensions = exts}

writerSettings :: WriterOptions
writerSettings = def {writerExtensions = exts}

-- Internal code

-- | Flatten a Pandoc 'Meta' into a well-structured JSON object.
--
-- Renders Pandoc text objects into plain strings along the way.
flattenMeta :: Meta -> Maybe (Either Text Value)
flattenMeta (Meta meta) = fmap toJSON . traverse go <$> guarded (not . null) meta
  where
    go :: MetaValue -> Either Text Value
    go (MetaMap m) = toJSON <$> traverse go m
    go (MetaList m) = toJSONList <$> traverse go m
    go (MetaBool m) = pure $ toJSON m
    -- My org-mode tags are ";"-separated.
    go (MetaString m) =
      if ";" `isInfixOf` m
        then pure $ toJSONList $ Data.Text.splitOn "; " m
        else pure $ toJSONList [m]
    go (MetaInlines m) =
      bimap show toJSON $
        runPure . plainWriter $
          Pandoc mempty [Plain m]
    go (MetaBlocks m) =
      bimap show toJSON $
        runPure . plainWriter $
          Pandoc mempty m
    plainWriter = writePlain def
