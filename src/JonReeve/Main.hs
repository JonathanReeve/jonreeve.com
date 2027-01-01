{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}

module JonReeve.Main where

-- Needed for citation processing

-- My modules

import Clay qualified as C
import Data.Aeson (FromJSON, fromJSON)
import Data.Aeson qualified as Aeson
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Text.Lazy qualified as LT
import Ema qualified
import JonReeve.CSS qualified as CSS
import JonReeve.CV qualified as CV
import JonReeve.Pandoc qualified as Pandoc
import JonReeve.RSS qualified as RSS
import JonReeve.SiteData qualified as SiteData
import JonReeve.Types
import Lucid
import Lucid.Base
import Optics.Core (Prism')
import PyF
import Text.Pandoc (Pandoc)
import System.FilePath (takeFileName)

parseJekyllFilename :: FilePath -> (String, String, String, String)
parseJekyllFilename fn =
  case T.splitOn "-" (T.pack (takeFileName fn)) of
    y : m : d : rest ->
      (T.unpack y, T.unpack m, T.unpack d, T.unpack $ T.intercalate "-" rest)
    _ ->
      error "Malformed filename"

-- | Check whether a parsed Pandoc post is a draft.
isDraftPost :: Pandoc -> Bool
isDraftPost doc =
  Pandoc.isDraftDoc doc || any ((== "draft") . T.toLower) (tags (getMeta doc))

publishedPosts :: Model -> Map BlogPostR (FilePath, Pandoc)
publishedPosts = Map.filter (not . isDraftPost . snd) . modelPosts

draftPosts :: Model -> Map BlogPostR (FilePath, Pandoc)
draftPosts = Map.filter (isDraftPost . snd) . modelPosts

-- | Convert the published posts we've read into Post types that can be read
-- by the RSS/Atom module, sorted newest-first with canonical URLs and RFC 3339 timestamps.
toPosts :: Prism' FilePath SR -> Model -> [RSS.Post]
toPosts rp model =
  List.reverse $
    sortOn RSS._postedOn $
      flip fmap (Map.toList $ publishedPosts model) $ \(br, (_, doc)) ->
        let r = R_BlogPost br
         in toPost r doc
  where
    toPost :: R -> Pandoc -> RSS.Post
    toPost r doc = RSS.Post postDate postUrl postContent postTitle
      where
        postDate = formatRfc3339 $ T.strip $ date (getMeta doc)
        relUrl = Ema.routeUrl rp (SR_Html r)
        normRel = if "/" `T.isPrefixOf` relUrl then relUrl else "/" <> relUrl
        postUrl = SiteData.domain <> normRel <> (if "/" `T.isSuffixOf` normRel then "" else "/")
        postContent = pandocToText doc
        postTitle = T.unwords $ T.words $ title (getMeta doc)
    formatRfc3339 :: Text -> Text
    formatRfc3339 d
      | T.length d == 10 && not ("T" `T.isInfixOf` d) = d <> "T00:00:00Z"
      | otherwise = d
    pandocToText :: Pandoc -> T.Text
    pandocToText doc = LT.toStrict $ Lucid.renderText $ Pandoc.render doc

stylesheet :: forall {m :: Type -> Type}. Applicative m => Text -> HtmlT m ()
stylesheet url = link_ [rel_ "stylesheet", href_ url]

script :: forall {t}. TermRaw [Attribute] (Text -> t) => Text -> t
script url = script_ [src_ url, async_ T.empty] T.empty

-- | Define your site HTML here
renderPage :: Prism' FilePath SR -> R -> Model -> Html ()
renderPage rp route val = html_ [lang_ "en"] $ do
  head_ $ do
    meta_ [httpEquiv_ "Content-Type", content_ "text/html; charset=utf-8"]
    when isNoIndexRoute $
      meta_ [name_ "robots", content_ "noindex, nofollow"]
    title_ routeTitle
    base_ [href_ "/"]
    mapM_
      stylesheet
      [ "/assets/css/spectre.min.css",
        "https://fonts.googleapis.com/css?family=Montserrat|Raleway",
        "https://cdn.jsdelivr.net/gh/highlightjs/cdn-release@10.2.0/build/styles/default.min.css"
      ]
    link_ [rel_ "icon", href_ "/images/favicon.svg", sizes_ "any", type_ "image/svg+xml"]
    link_
      [ rel_ "alternate",
        type_ "application/atom+xml",
        makeAttribute "title" SiteData.siteName,
        href_ "/feed.xml"
      ]
    -- <link rel="icon" href="images/favicon.svg" sizes="any" type="image/svg+xml">
    style_ [type_ "text/css"] $ C.render CSS.pageStyle
    style_ [type_ "text/css"] ("@page{margin: 3cm;}" :: Html ())
  body_ $ do
    div_ [id_ "headerWrapper"] $ do
      header_ [class_ "navbar"] $ do
        section_ [class_ "navbar-section"] $ do
          a_ [class_ "navbar-brand", href_ $ Ema.routeUrl rp (SR_Html R_Index)] $ do
            "Jonathan Reeve: "
            span_ [] "Computational Literary Analysis"
        section_ [class_ "navbar-section"] $ do
          ul_ [class_ "nav"] $ do
            li_ [class_ "nav-item"] $ a_ [href_ "/#posts"] "posts"
            navItem (SR_Html R_CV) "cv"
            navItem (SR_Html R_Tags) "tags"
            navItem SR_Feed "feed"
    div_ [class_ "container"] $ do
      content
    footer_ [] $ do
      div_ [class_ "container"] $ do
        div_ [class_ "columns"] $ do
          div_ [class_ "column col-8"] $ CV.md2Html SiteData.coda
          div_ [class_ "column col-4"] $ do
            div_ [class_ "icons"] $ do
              a_ [href_ "http://github.com/JonathanReeve"] gitHubIcon
              a_
                [ href_ "https://hcommons.social/@JonathanReeve",
                  rel_ "me",
                  makeAttribute "aria-label" "Mastodon (@JonathanReeve@hcommons.social)",
                  makeAttribute "title" "@JonathanReeve@hcommons.social"
                ]
                mastodonIcon
              a_ [href_ "mailto:jonathan@jonreeve.com"] emailIcon
        -- a_ [href_ "https://matrix.to/#/@jon.reeve:matrix.org"] chatIcon
        script_
          [ makeAttribute "data-goatcounter" "https://jonreeve.goatcounter.com/count",
            async_ T.empty,
            src_ "https://gc.zgo.at/count.js"
          ]
          T.empty
        script_ [src_ "/assets/js/jquery-3.5.1.min.js"] T.empty
        script_ [src_ "/assets/js/main.js"] T.empty
        script_ [src_ "https://cdn.jsdelivr.net/gh/highlightjs/cdn-release@10.2.0/build/highlight.min.js"] T.empty
        script_
          []
          ( "if(!window.__mathjaxLoaded){window.__mathjaxLoaded=true;var s=document.createElement('script');s.id='MathJax-script';s.async=true;s.src='https://cdn.jsdelivr.net/npm/mathjax@3/es5/tex-mml-chtml.js';s.onload=function(){s.remove();};document.head.appendChild(s);}else if(window.MathJax&&window.MathJax.typesetPromise){window.MathJax.typesetPromise();}" ::
              Text
          )
        script_ [] ("if(window.hljs){hljs.initHighlightingOnLoad();}" :: Text)
        when routeHasCharts $
          script_ [src_ "/assets/js/charts.js"] T.empty
  where
    isNoIndexRoute :: Bool
    isNoIndexRoute = case route of
      R_Drafts -> True
      R_BlogPost k -> maybe False (isDraftPost . snd) $ modelLookup k val
      _ -> False

    routeHasCharts :: Bool
    routeHasCharts = case route of
      R_BlogPost k -> maybe False (Pandoc.hasCharts . snd) $ modelLookup k val
      _ -> False

    navItem :: SR -> Html () -> Html ()
    navItem r label = li_ [class_ "nav-item"] $ a_ [href_ url] label
      where
        url = Ema.routeUrl rp r

    routeTitle :: Html ()
    routeTitle = case route of
      R_Index -> "Posts"
      R_Tags -> "Tags"
      R_CV -> "CV"
      R_Drafts -> "Drafts"
      R_BlogPost k ->
        toHtml $ title $ maybe (error "missing!") (getMeta . snd) $ modelLookup k val
    content :: Html ()
    content = case route of
      R_Index -> do
        section_ [id_ "greeting"] $ do
          CV.md2Html SiteData.greeting
          div_ [class_ "icons"] $ do
            img_ [src_ "assets/images/noun_Book_1593490.svg"]
            img_ [src_ "assets/images/plus.svg"]
            img_ [src_ "assets/images/noun_retro computer_1905469.svg"]
            img_ [src_ "assets/images/equal.svg"]
            img_ [src_ "assets/images/noun_education_1909997.svg"]
        main_ [class_ "container"] $
          forM_ (zip [0 :: Int ..] $ List.reverse $ Map.toList $ publishedPosts val) $ \(idx, (r, (_, src))) -> do
            section_ [id_ "postList"] $ do
              li_ ([class_ "post"] <> [id_ "posts" | idx == 0]) $ do
                let meta = getMeta src
                div_ [vocab_ "https://schema.org", typeof_ "blogPosting"] $ do
                  h2_ [class_ "postTitle", property_ "headline"] $ a_ [href_ (Ema.routeUrl rp $ SR_Html $ R_BlogPost r)] $ toHtml $ title meta
                  p_ [class_ "meta"] $ do
                    span_ [class_ "date", property_ "datePublished", content_ (date meta)] $ toHtml $ T.concat ["(", date meta, ")"]
                    span_ [class_ "tags", property_ "keywords", content_ (T.intercalate "," (tags meta))] $ do
                      " in"
                      mapM_ mkTag (tags meta)
        where
          mkTag :: Text -> Html ()
          mkTag tag = a_ [class_ "chip", rel_ "tag", href_ ("/tags/#" <> tag)] $ toHtml tag
      R_Tags -> do
        h1_ routeTitle
        let rposts = Map.toList $ publishedPosts val
            tagMap = groupByTag $ fmap (fmap snd) rposts
        div_ $
          forM_ (sortOn (T.toLower . fst) $ Map.toList tagMap) $ \(tag, rs) -> do
            a_ [id_ tag] mempty
            h2_ $ toHtml tag
            ul_ $
              forM_ rs $ \(r, src) -> do
                li_ [class_ "pages"] $ do
                  let meta = getMeta src
                  b_ $ a_ [href_ (Ema.routeUrl rp $ SR_Html $ R_BlogPost r)] $ toHtml $ title meta
      R_Drafts -> do
        h1_ "Draft Posts"
        aside_ [class_ "draft-banner"] $
          p_ [] "Unpublished drafts for review and revision. These posts are excluded from the main index, tags page, and RSS feed."
        main_ [class_ "container"] $
          forM_ (List.reverse $ Map.toList $ draftPosts val) $ \(r, (_, src)) -> do
            section_ [id_ "postList"] $ do
              li_ [class_ "post"] $ do
                let meta = getMeta src
                div_ [] $ do
                  h2_ [class_ "postTitle"] $ do
                    span_ [class_ "chip draft-chip"] "DRAFT"
                    " "
                    a_ [href_ (Ema.routeUrl rp $ SR_Html $ R_BlogPost r)] $ toHtml $ title meta
                  p_ [class_ "meta"] $ do
                    span_ [class_ "date"] $ toHtml $ T.concat ["(", date meta, ")"]
      R_CV -> do
        main_ [class_ "container"] $ do
          h1_ "Curriculum Vitae"
          h2_ "Jonathan Reeve"
          CV.cv
      R_BlogPost srcPath -> do
        h1_ routeTitle
        article_ $
          case modelLookup srcPath val of
            Nothing -> error "missing"
            Just (fp, doc) -> do
              let (y, m, d, _) = parseJekyllFilename fp
              when (isDraftPost doc) $
                aside_ [class_ "draft-banner"] $ do
                  span_ [class_ "chip draft-chip"] "DRAFT"
                  " This post is an unpublished draft and has not yet been reviewed or finalized."
              p_ [fmt|Posted {y}-{m}-{d}|]
              Pandoc.render doc
        case modelLookup srcPath val of
          Just (_, doc) | not (isDraftPost doc) -> do
            hr_ []
            p_ [] "I welcome your comments and annotations in the Hypothes.is sidebar to the right. →"
            script_
              []
              ( "if(!window.__hypothesisLoaded){window.__hypothesisLoaded=true;var h=document.createElement('script');h.async=true;h.src='https://hypothes.is/embed.js';h.onload=function(){h.remove();};document.head.appendChild(h);}" ::
                  Text
              )
          _ -> mempty

groupByTag :: Foldable t => t (a, Pandoc) -> Map Text [(a, Pandoc)]
groupByTag as =
  Map.fromListWith (<>) $
    flip concatMap as $ \(r, doc) ->
      (,[(r, doc)]) <$> tags (getMeta doc)

-- | This is rather complicated.
-- @#+tags:@ and @#+filetags:@ aren't recognized by Pandoc as metadata tags.
-- But @keywords@ is. So we'll use keywords but then parse them here as tags.
data SrcMeta = SrcMeta
  { title :: Text,
    date :: Text,
    tags :: [Text]
  }
  deriving (Show, Eq, Generic)

instance FromJSON SrcMeta where
  parseJSON (Aeson.Object v) = do
    title <- v Aeson..: "title"
    date <- v Aeson..: "date"
    tags <- v Aeson..: "keywords"
    return SrcMeta {title = title, date = date, tags = map T.strip (T.splitOn ";" tags)}

-- | Get metadata from Markdown's YAML block
getMeta :: Pandoc -> SrcMeta
getMeta src = case Pandoc.extractMeta src of
  Nothing -> error "No YAML metadata"
  Just (Left e) -> error e
  Just (Right val) -> case fromJSON val of
    Aeson.Error e -> do
      error $ "JSON error: " <> show e <> " in " <> show val
    Aeson.Success v -> v

-- Schema.org RDFa
vocab_, typeof_, property_ :: Text -> Attribute
vocab_ = makeAttribute "vocab"
typeof_ = makeAttribute "typeof"
property_ = makeAttribute "property"

path_ :: Applicative m => [Attribute] -> HtmlT m ()
path_ = with (makeElementNoEnd "path")

viewBox_ :: Text -> Attribute
viewBox_ = makeAttribute "viewBox"

d_ :: Text -> Attribute
d_ = makeAttribute "d"

fill_ :: Text -> Attribute
fill_ = makeAttribute "fill"

svgObj_ :: Functor m => [Attribute] -> HtmlT m a -> HtmlT m a
svgObj_ = with (makeElement "svg")

svgIcon_ :: Text -> Html ()
svgIcon_ svgPath =
  svgObj_
    [ xmlns_ "http://www.w3.org/2000/svg",
      viewBox_ "0 0 448 512",
      fill_ "#fafafa",
      width_ "3em",
      height_ "3em"
    ]
    $ path_ [d_ svgPath]

mastodonIcon :: Html ()
mastodonIcon =
  svgIcon_
    [fmt|M433 179.11c0-97.2-63.71-125.7-63.71-125.7-62.52-28.7-228.56-28.4-290.48 0
0 0-63.72 28.5-63.72 125.7 0 115.7-6.6 259.4 105.63 289.1 40.51 10.7 75.32 13
103.33 11.4 50.81-2.8 79.32-18.1 79.32-18.1l-1.7-36.9s-36.31 11.4-77.12
10.1c-40.41-1.4-83-4.4-89.63-54a102.54 102.54 0 0 1-.9-13.9c85.63 20.9 158.65
9.1 178.75 6.7 56.12-6.7 105-41.3 111.23-72.9 9.8-49.8 9-121.5 9-121.5zm-75.12
125.2h-46.63v-114.2c0-49.7-64-51.6-64 6.9v62.5h-46.33V197c0-58.5-64-56.6-64-6.9v114.2H90.19c0-122.1-5.2-147.9
18.41-175 25.9-28.9 79.82-30.8 103.83 6.1l11.6 19.5 11.6-19.5c24.11-37.1
78.12-34.8 103.83-6.1 23.71 27.3 18.4 53 18.4 175z|]

gitHubIcon :: Html ()
gitHubIcon =
  svgIcon_
    [fmt|M400 32H48C21.5 32 0 53.5 0 80v352c0 26.5 21.5 48 48
48h352c26.5 0 48-21.5 48-48V80c0-26.5-21.5-48-48-48zM277.3 415.7c-8.4
1.5-11.5-3.7-11.5-8 0-5.4.2-33 .2-55.3 0-15.6-5.2-25.5-11.3-30.7 37-4.1 76-9.2
76-73.1 0-18.2-6.5-27.3-17.1-39 1.7-4.3 7.4-22-1.7-45-13.9-4.3-45.7 17.9-45.7
17.9-13.2-3.7-27.5-5.6-41.6-5.6-14.1 0-28.4 1.9-41.6 5.6 0
0-31.8-22.2-45.7-17.9-9.1 22.9-3.5 40.6-1.7 45-10.6 11.7-15.6 20.8-15.6 39 0
63.6 37.3 69 74.3 73.1-4.8 4.3-9.1 11.7-10.6 22.3-9.5 4.3-33.8
11.7-48.3-13.9-9.1-15.8-25.5-17.1-25.5-17.1-16.2-.2-1.1 10.2-1.1 10.2 10.8 5
18.4 24.2 18.4 24.2 9.7 29.7 56.1 19.7 56.1 19.7 0 13.9.2 36.5.2 40.6 0 4.3-3
9.5-11.5 8-66-22.1-112.2-84.9-112.2-158.3 0-91.8 70.2-161.5 162-161.5S388 165.6
388 257.4c.1 73.4-44.7 136.3-110.7
158.3zm-98.1-61.1c-1.9.4-3.7-.4-3.9-1.7-.2-1.5 1.1-2.8 3-3.2 1.9-.2 3.7.6 3.9
1.9.3 1.3-1 2.6-3 3zm-9.5-.9c0 1.3-1.5 2.4-3.5 2.4-2.2.2-3.7-.9-3.7-2.4 0-1.3
1.5-2.4 3.5-2.4 1.9-.2 3.7.9 3.7 2.4zm-13.7-1.1c-.4 1.3-2.4 1.9-4.1
1.3-1.9-.4-3.2-1.9-2.8-3.2.4-1.3 2.4-1.9 4.1-1.5 2 .6 3.3 2.1 2.8
3.4zm-12.3-5.4c-.9 1.1-2.8.9-4.3-.6-1.5-1.3-1.9-3.2-.9-4.1.9-1.1 2.8-.9 4.3.6
1.3 1.3 1.8 3.3.9 4.1zm-9.1-9.1c-.9.6-2.6 0-3.7-1.5s-1.1-3.2 0-3.9c1.1-.9 2.8-.2
3.7 1.3 1.1 1.5 1.1 3.3 0
4.1zm-6.5-9.7c-.9.9-2.4.4-3.5-.6-1.1-1.3-1.3-2.8-.4-3.5.9-.9 2.4-.4 3.5.6 1.1
1.3 1.3 2.8.4 3.5zm-6.7-7.4c-.4.9-1.7 1.1-2.8.4-1.3-.6-1.9-1.7-1.5-2.6.4-.6
1.5-.9 2.8-.4 1.3.7 1.9 1.8 1.5 2.6z|]

emailIcon :: Html ()
emailIcon =
  svgIcon_
    [fmt|M400 32H48C21.49 32 0 53.49 0 80v352c0 26.51 21.49 48
48 48h352c26.51 0 48-21.49 48-48V80c0-26.51-21.49-48-48-48zM178.117
262.104C87.429 196.287 88.353 196.121 64 177.167V152c0-13.255 10.745-24
24-24h272c13.255 0 24 10.745 24 24v25.167c-24.371 18.969-23.434 19.124-114.117
84.938-10.5 7.655-31.392 26.12-45.883
25.894-14.503.218-35.367-18.227-45.883-25.895zM384 217.775V360c0 13.255-10.745
24-24 24H88c-13.255 0-24-10.745-24-24V217.775c13.958 10.794 33.329 25.236 95.303
70.214 14.162 10.341 37.975 32.145 64.694 32.01 26.887.134 51.037-22.041
64.72-32.025 61.958-44.965 81.325-59.406 95.283-70.199z|]

chatIcon :: Html ()
chatIcon =
  svgIcon_
    [fmt|M447.1 0h-384c-35.25 0-64 28.75-64 63.1v287.1c0 35.25
28.75 63.1 64 63.1h96v83.98c0 9.836 11.02 15.55 19.12 9.7l124.9-93.68h144c35.25
0 64-28.75 64-63.1V63.1C511.1 28.75 483.2 0 447.1 0zM464 352c0 8.75-7.25 16-16
16h-160l-80 60v-60H64c-8.75 0-16-7.25-16-16V64c0-8.75 7.25-16 16-16h384c8.75 0
16 7.25 16 16V352z|]
