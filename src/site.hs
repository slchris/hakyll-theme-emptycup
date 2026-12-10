{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import           Control.Exception            (IOException, finally, try)
import           Control.Monad                (forM, forM_)
import           System.IO.Unsafe             (unsafePerformIO)
import           System.Environment           (lookupEnv)
import qualified Data.Yaml                    as Yaml
import           Data.Aeson                   (FromJSON (..), withObject, (.:?), (.!=))
import           Data.Bits                    (shiftR, xor, (.&.))
import           Data.Char                    (isAlpha, isDigit, isSpace, toLower)
import           Data.List                    (intercalate, isSuffixOf, nub, sortBy)
import qualified Data.Set                     as Set
import           Data.Maybe                   (fromMaybe, mapMaybe)
import           Data.Ord                     (comparing, Down (..))
import           Data.Time.Clock              (UTCTime)
import           Data.Time.Format             (defaultTimeLocale, formatTime,
                                               parseTimeM)
import           Data.Time.LocalTime          (ZonedTime)
import           Data.Word                    (Word64, Word8)
import qualified Data.ByteString              as ByteString
import qualified Data.ByteString.Lazy         as LBS
import qualified Data.Text                    as T
import qualified Data.Text.IO                 as TIO
import           System.Directory             (createDirectoryIfMissing,
                                               doesDirectoryExist, doesFileExist,
                                               getTemporaryDirectory, listDirectory,
                                               removeFile)
import           System.FilePath              (dropExtension, takeBaseName,
                                               takeDirectory, takeExtension,
                                               takeFileName, (</>))
import           System.Exit                  (ExitCode (..))
import           System.IO                    (hClose, hPutStrLn, openTempFile, stderr)
import           System.Process               (readProcessWithExitCode)
import           Text.Pandoc                  (runPure)
import           Text.Pandoc.Definition
import           Text.Pandoc.Options
import           Text.Pandoc.Extensions         (Extension (Ext_implicit_figures, Ext_tex_math_dollars),
                                               disableExtension)
import           Text.Pandoc.Readers          (readMarkdown, readOrg)
import           Text.Pandoc.Walk             (query, walk)
import           Text.Pandoc.Writers          (writeHtml5String)

import           Hakyll
import           Hakyll.Web.Pandoc            (defaultHakyllReaderOptions,
                                               defaultHakyllWriterOptions)

--------------------------------------------------------------------------------
-- 站点配置（从 config.yaml 读取；可用环境变量 SITE_CONFIG 指定路径）
--------------------------------------------------------------------------------

data SiteConfig = SiteConfig
  { cfgTitle        :: String
  , cfgEnTitle      :: String
  , cfgBaseUrl      :: String
  , cfgAuthorName   :: String
  , cfgAuthorEmail  :: String
  , cfgAuthorLink   :: String
  , cfgGithub       :: String
  , cfgPostsPerPage :: Int
  , cfgDesc         :: String
  , cfgEnDesc       :: String
  , cfgUtterances   :: String
  , cfgIncludeDrafts :: Bool
  , cfgGoogleVerification :: String
  , cfgGoogleAnalytics    :: String
  } deriving (Show)

-- 一次性加载（全局只读）
siteConfig :: SiteConfig
siteConfig = unsafePerformIO loadConfig
{-# NOINLINE siteConfig #-}

loadConfig :: IO SiteConfig
loadConfig = do
  path <- fromMaybe "config.yaml" <$> lookupEnv "SITE_CONFIG"
  exists <- doesFileExist path
  if exists
    then do
      raw <- ByteString.readFile path
      case Yaml.decodeEither' raw of
        Left err -> ioError (userError ("读取 " ++ path ++ " 失败: " ++ show err))
        Right c  -> pure c
    else do
      hPutStrLn stderr ("[warn] 未找到 " ++ path ++ "，使用内置默认配置")
      pure defaultConfig

defaultConfig :: SiteConfig
defaultConfig = SiteConfig
  { cfgTitle        = "EmptyCup"
  , cfgEnTitle      = "EmptyCup"
  , cfgBaseUrl      = "https://example.com"
  , cfgAuthorName   = "Your Name"
  , cfgAuthorEmail  = "you@example.com"
  , cfgAuthorLink   = "https://github.com/you"
  , cfgGithub       = "you"
  , cfgPostsPerPage = 10
  , cfgDesc         = ""
  , cfgEnDesc       = ""
  , cfgUtterances   = ""
  , cfgIncludeDrafts = False
  , cfgGoogleVerification = ""
  , cfgGoogleAnalytics    = ""
  }

-- 兼容原有常量名（内部各处使用）
siteTitle :: String
siteTitle = cfgTitle siteConfig

enSiteTitle :: String
enSiteTitle = cfgEnTitle siteConfig

siteBaseUrl :: String
siteBaseUrl = cfgBaseUrl siteConfig

authorName :: String
authorName = cfgAuthorName siteConfig

authorEmail :: String
authorEmail = cfgAuthorEmail siteConfig

authorLink :: String
authorLink = cfgAuthorLink siteConfig

githubUser :: String
githubUser = cfgGithub siteConfig

googleVerification :: String
googleVerification = cfgGoogleVerification siteConfig

googleAnalyticsId :: String
googleAnalyticsId = cfgGoogleAnalytics siteConfig

postsPerPage :: Int
postsPerPage = cfgPostsPerPage siteConfig

includeDrafts :: Bool
includeDrafts = cfgIncludeDrafts siteConfig

-- 从 config.yaml 解析（缺失字段用默认值）
instance FromJSON SiteConfig where
  parseJSON = withObject "SiteConfig" $ \o -> do
    d <- o .:? "postsPerPage" .!= 10
    t <- o .:? "title" .!= ("My Blog" :: String)
    et <- o .:? "enTitle" .!= t
    bu <- o .:? "baseUrl" .!= ("https://example.com" :: String)
    an <- o .:? "authorName" .!= ("Your Name" :: String)
    ae <- o .:? "authorEmail" .!= ("you@example.com" :: String)
    al <- o .:? "authorLink" .!= ("" :: String)
    gh <- o .:? "github" .!= ("" :: String)
    de <- o .:? "description" .!= ("" :: String)
    ede <- o .:? "enDescription" .!= de
    ut <- o .:? "utterancesRepo" .!= ("" :: String)
    idr <- o .:? "includeDrafts" .!= False
    gv <- o .:? "googleSiteVerification" .!= ("" :: String)
    ga <- o .:? "googleAnalyticsId" .!= ("" :: String)
    pure SiteConfig
      { cfgTitle = t, cfgEnTitle = et, cfgBaseUrl = bu
      , cfgAuthorName = an, cfgAuthorEmail = ae, cfgAuthorLink = al
      , cfgGithub = gh, cfgPostsPerPage = d
      , cfgDesc = de, cfgEnDesc = ede, cfgUtterances = ut
      , cfgIncludeDrafts = idr
      , cfgGoogleVerification = gv, cfgGoogleAnalytics = ga }

--------------------------------------------------------------------------------
-- 文章摘要（脱离 Hakyll 的 YAML 元数据，直接从 Pandoc Meta 生成）
--------------------------------------------------------------------------------

data PostInfo = PostInfo
  { piUrl        :: String
  , piTitle      :: String
  , piDate       :: String   -- YYYY-MM-DD（用于排序/显示/分组）
  , piRawDate    :: String   -- 原始日期串（含时分秒与时区，供 RSS）
  , piDesc       :: String
  , piTags       :: [String]
  , piCategories :: [String]
  , piSeries     :: [String]
  , piPin        :: Bool
  }

--------------------------------------------------------------------------------
-- 主入口
--------------------------------------------------------------------------------

main :: IO ()
main = do
  allPostFs <- postFiles "content/posts"
  postFs    <- postFilesToBuild allPostFs
  tagList   <- collectTermsFor postFs "tags" False
  catList   <- collectTermsFor postFs "categories" False
  serList   <- collectTermsFor postFs "series" False
  etagList  <- collectTermsFor postFs "tags" True
  ecatList  <- collectTermsFor postFs "categories" True
  eserList  <- collectTermsFor postFs "series" True
  let publishedDirs = nub (map takeDirectory postFs)
      allDirs       = nub (map takeDirectory allPostFs)
      draftDirs     = [ d | d <- allDirs, d /= "content/posts"
                          , d `notElem` publishedDirs ]
  imgs <- collectImages draftDirs
  pageFs <- pageFiles
  -- 有首图的文章 -> 社交卡片任务：(/posts/<slug>/og.jpg 输出, 源首图)
  let cardSources = dedupOn fst
        [ (cardDirOf fp ++ "/og.jpg", imgPath)
        | fp <- postFs
        , Just raw <- [safeReadPostRaw fp]
        , Just imgPath <- [firstLocalImagePath fp raw] ]
  -- 所有会被构建的页面 URL 集合（用于判断 hreflang 对端是否存在）
  let builtUrls = Set.fromList (map postUrlOf postFs ++ map pageUrlOf pageFs)
  hakyllWith config $
    rules postFs pageFs builtUrls cardSources tagList catList serList etagList ecatList eserList imgs

-- 递归收集 content/ 下所有位图（png/jpg/jpeg/webp）；草稿目录的图不收集
collectImages :: [FilePath] -> IO [FilePath]
collectImages drafts = go "content"
  where
    rasters = [".png",".jpg",".jpeg",".PNG",".JPG",".JPEG",".webp"]
    go dir = do
      exists <- doesDirectoryExist dir
      if not exists then return [] else do
        entries <- listDirectory dir
        fmap concat $ forM entries $ \e -> do
          let p = dir </> e
          isDir <- doesDirectoryExist p
          if isDir then go p
            else return (if takeExtension p `elem` rasters
                            && not (underDraftDir drafts p)
                           then [p] else [])

underDraftDir :: [FilePath] -> FilePath -> Bool
underDraftDir drafts p = any (\d -> (d ++ "/") `isPrefixOf` p) drafts

-- en=True 只取英文文章的术语；传进来的文件已按 includeDrafts 过滤
collectTermsFor :: [FilePath] -> String -> Bool -> IO [String]
collectTermsFor files field en = do
  termLists <- forM files $ \fp -> do
    let isEn = ".en." `isInfix` takeFileName fp
    if isEn /= en then return [] else do
      raw <- T.unpack <$> TIO.readFile fp
      let (t, c, s) = parseOrgTerms raw
      return $ case field of
        "tags"       -> t
        "categories" -> c
        "series"     -> s
        _            -> []
  return (nub (concat termLists))

postFiles :: FilePath -> IO [FilePath]
postFiles dir = do
  exists <- doesDirectoryExist dir
  if not exists then return [] else do
    entries <- listDirectory dir
    fmap concat $ forM entries $ \e -> do
      let p = dir </> e
      isDir <- doesDirectoryExist p
      if isDir
        then do
          fs <- listDirectory p
          return [ p </> f | f <- fs
                 , takeExtension f `elem` [".org", ".md"] ]
        else return (if takeExtension p `elem` [".org", ".md"] then [p] else [])

-- 本次构建纳入的文章：includeDrafts=False 时排除 draft: true
postFilesToBuild :: [FilePath] -> IO [FilePath]
postFilesToBuild files
  | includeDrafts = return files
  | otherwise = do
      flags <- mapM isDraftFile files
      return [ fp | (fp, draft) <- zip files flags, not draft ]

-- 读取文章源文本（供扫描首图用）；读取失败返回 Nothing
safeReadPostRaw :: FilePath -> Maybe String
safeReadPostRaw fp = unsafePerformIO $ do
  r <- try (T.unpack <$> TIO.readFile fp) :: IO (Either IOException String)
  pure $ either (const Nothing) Just r
{-# NOINLINE safeReadPostRaw #-}

-- 独立页面源文件（与 pageRule 的匹配范围一致，排除 posts 与首页 _index）
pageFiles :: IO [FilePath]
pageFiles = do
  exists <- doesDirectoryExist "content"
  if not exists then return [] else do
    entries <- listDirectory "content"
    fmap concat $ forM entries $ \e -> do
      let p = "content" </> e
      isDir <- doesDirectoryExist p
      if isDir
        then do
          fs <- listDirectory p
          return [ p </> f | f <- fs
                 , takeExtension f `elem` [".org", ".md"]
                 , takeFileName f /= "_index.md"
                 , takeFileName f /= "_index.en.md" ]
        else return [ p | takeExtension p `elem` [".org", ".md"]
                        , takeFileName p /= "_index.md"
                        , takeFileName p /= "_index.en.md" ]

rules :: [FilePath] -> [FilePath] -> Set.Set String -> [(String, FilePath)] -> [String] -> [String] -> [String] -> [String] -> [String] -> [String] -> [FilePath] -> Rules ()
rules postFs pageFs builtUrls cardSources allTags allCats allSeries enTags enCats enSeries imagePaths = do
  let isEnFp  = isInfix ".en." . takeFileName
      zhCount = length (filter (not . isEnFp) postFs)
      enCount = length (filter isEnFp postFs)
  -- 静态资源
  match "css/**"                $ route idRoute >> compile copyFileCompiler
  match "js/**"                 $ route idRoute >> compile copyFileCompiler
  -- CSS、JS 的内容版本号（不输出文件），模板里用 $assetUrl("css/main.css")$ 取带版本号的地址
  match ("css/**" .||. "js/**") $ version "v" $ compile $ fmap contentVersion <$> getResourceLBS
  match "lib/**"                $ route idRoute >> compile copyFileCompiler
  match "images/**"             $ route idRoute >> compile copyFileCompiler
  match "favicon-*"             $ route idRoute >> compile copyFileCompiler
  match "apple-touch-icon.png"  $ route idRoute >> compile copyFileCompiler
  match "android-chrome-*.png"  $ route idRoute >> compile copyFileCompiler
  match "mstile-*.png"          $ route idRoute >> compile copyFileCompiler
  match "safari-pinned-tab.svg" $ route idRoute >> compile copyFileCompiler
  match "favicon.ico"           $ route idRoute >> compile copyFileCompiler
  match "browserconfig.xml"     $ route idRoute >> compile copyFileCompiler
  match "site.webmanifest"      $ route idRoute >> compile copyFileCompiler
  match "CNAME"                 $ route idRoute >> compile copyFileCompiler
  match "*.asc"                 $ route idRoute >> compile copyFileCompiler

  -- 模板
  match "templates/*" $ compile templateBodyCompiler

  -- 文章：md 与 org 都支持；includeDrafts=False 时跳过 draft: true
  let postRules = do
        route postRoute
        compile $ do
          rawText <- getResourceString
          pandocItem <- readPandocAny
          let raw = itemBody rawText
              terms = parseOrgTerms raw
              (withIds, tocHtml) = addHeadingIds (itemBody pandocItem)
              pandocWithToc = fmap (const withIds) pandocItem
              hasMath = hasMathIn (itemBody pandocItem)
          ident <- getUnderlying
          let fpName = takeFileName (toFilePath ident)
              isEn = ".en." `isInfix` fpName
              prefix = if isEn then "en/" else ""
              hreflangHtml = altLangHtml builtUrls (toFilePath ident)
          ctx0 <- pandocContext pandocItem
          let ctx = ctx0 <> constField "langSwitchUrl" (langSwitchFor builtUrls (toFilePath ident) isEn) <> baseTemplateFor isEn <> constField "hreflang" hreflangHtml
          metaItem <- makeItem (encodeMetaWithTerms (itemBody pandocItem) terms (metaPin (itemBody pandocItem)) :: String)
          saveSnapshot "meta" metaItem
          -- 系列导航（同语言）
          allInfos <- loadPostInfosFor isEn
          mUrl <- getRoute ident
          let (curTags, curCats, curSeries) = terms
              curUrl = maybe "/" id mUrl
              seriesNav = if null curSeries then ""
                          else renderSeriesNav isEn (head curSeries) curUrl allInfos
              relatedHtml = renderRelated isEn curUrl allInfos
              postNavHtml = renderPostNav isEn curUrl allInfos
              ogImage = ogImageFor (toFilePath ident) raw
              tagsHtml = renderTermsP prefix "tags" "" curTags
              catsHtml = renderTermsP prefix "categories" "" curCats
              meta0 = getMeta (itemBody pandocItem)
              pTitle = metaString "title" meta0
              pDesc  = metaString "description" meta0
              pDate  = dateKey (metaString "date" meta0)
              pMod   = let lm = dateKey (metaString "lastmod" meta0) in if null lm then pDate else lm
              jsonLd = jsonLdBlock $
                blogPostingJsonLd pTitle pDesc
                  (joinUrl siteBaseUrl ("/" ++ curUrl)) pDate pMod ogImage
                  authorName authorLink curTags
          ( renderHtml pandocWithToc
              >>= saveSnapshot "content"
              >>= loadAndApplyTemplate "templates/post.html"
                    ( ctx <> constField "toc" tocHtml
                         <> optField "hasToc" (if null tocHtml then "" else "1")
                         <> optField "seriesNav" seriesNav
                         <> optField "postTags" tagsHtml
                         <> optField "postCategories" catsHtml
                         <> optField "postNav" postNavHtml
                         <> optField "relatedPosts" relatedHtml )
              >>= loadAndApplyTemplate "templates/default.html"
                    (constField "ogImage" ogImage <> ctx <> constField "isPost" "1"
                     <> constField "jsonLd" jsonLd
                     <> (if hasMath then constField "hasMath" "1" else mempty)) )
  if includeDrafts
    then match postSourcePattern postRules
    else match (fromList (map fromFilePath postFs)) postRules

  -- 文章内位图：复制原图（供 lightbox 的原图链接）；草稿目录的图不复制
  match (fromList (map fromFilePath imagePaths)) $ do
    route postImageRoute
    compile copyFileCompiler

  -- webp 展示变体（启动时扫描，逐张生成）
  forM_ imagePaths $ \fp -> create [fromFilePath (webpDest fp)] $ do
    route idRoute
    compile $ do
      bytes <- unsafeCompiler (makeWebpBytes fp)
      makeItem bytes

  -- 各文章首图对应的 1200x630 JPEG 社交卡片（写到 /posts/<slug>/og.jpg）
  -- cardSources 由 main 预先扫描首图得到：(输出路径, 源图路径)
  forM_ cardSources $ \(outPath, srcImg) ->
    create [fromFilePath outPath] $ do
      route idRoute
      compile $ do
        bytes <- unsafeCompiler (makeSocialCardBytes srcImg)
        makeItem bytes


  -- 需要 imagePath 与输出同名的路由（create 已指定），此处略

  -- 独立页面
  match (("content/**.org" .||. "content/**.md")
     .&&. complement "content/posts/**"
     .&&. complement "content/_index.md"
     .&&. complement "content/_index.en.md") $ do
    route pageRoute
    compile $ do
      pandocItem <- readPandocAny
      ident <- getUnderlying
      let isEn = ".en." `isInfix` takeFileName (toFilePath ident)
          hreflangHtml = altLangHtml builtUrls (toFilePath ident)
          hasMath = hasMathIn (itemBody pandocItem)
      ctx0 <- pandocContext pandocItem
      let ctx = ctx0 <> constField "langSwitchUrl" (langSwitchFor builtUrls (toFilePath ident) isEn) <> baseTemplateFor isEn <> constField "hreflang" hreflangHtml
             <> (if hasMath then constField "hasMath" "1" else mempty)
      renderHtml pandocItem
        >>= loadAndApplyTemplate "templates/page.html" ctx
        >>= loadAndApplyTemplate "templates/default.html" ctx

  -- 中文站页面
  languageSite "" False allTags allCats allSeries zhCount

  -- 英文站页面（/en/）
  languageSite "en/" True enTags enCats enSeries enCount

  -- Sitemap 与 robots.txt
  create ["sitemap.xml"] $ do
    route idRoute
    compile $ do
      items <- loadAllSnapshots postSourcePattern "meta"
      entries <- forM items $ \item -> do
        let body = itemBody item
            (_, dateS, _, _, _, _, _) = decodeMeta body
            lm = metaLastmodOf body
            stamp = if null lm then dateKey dateS else dateKey lm
        murl <- getRoute (itemIdentifier item)
        return (maybe "" id murl, stamp)
      -- 首页 + 归档/分类法列表页 + 独立页 + taxonomy 明细页
      let langHome = [ "/", "/en/", "/posts.html", "/en/posts.html"
                     , "/tags.html", "/en/tags.html"
                     , "/categories.html", "/en/categories.html"
                     , "/series.html", "/en/series.html" ]
          pageUrls = map pageUrlOf pageFs
          termUrls dir terms = [ "/" ++ dir ++ "/" ++ slug t ++ ".html" | t <- terms ]
          taxonomyUrls =
               termUrls "tags" allTags ++ termUrls "en/tags" enTags
            ++ termUrls "categories" allCats ++ termUrls "en/categories" enCats
            ++ termUrls "series" allSeries ++ termUrls "en/series" enSeries
      makeItem (renderSitemap (langHome ++ pageUrls ++ taxonomyUrls)
                [ (u, d) | (u, d) <- entries, not (null u) ])

  create ["robots.txt"] $ do
    route idRoute
    compile $ makeItem (renderRobots (withSlash siteBaseUrl ++ "sitemap.xml"))

--------------------------------------------------------------------------------
-- 文章列表装配
--------------------------------------------------------------------------------

-- 文章源文件（md/org）的匹配模式，供 loadAllSnapshots 使用
postSourcePattern :: Pattern
postSourcePattern = "content/posts/**.org" .||. "content/posts/**.md"

-- 从 "meta" 快照提取文章信息，按日期倒序。en=False 取中文，True 取英文
loadPostInfosFor :: Bool -> Compiler [PostInfo]
loadPostInfosFor en = do
  items <- loadAllSnapshots postSourcePattern "meta"
  infos <- forM items $ \item -> do
    let (title, dateS, desc, tags, cats, seri, pin) = decodeMeta (itemBody item)
    murl <- getRoute (itemIdentifier item)
    let url = maybe "/" id murl
    return $ PostInfo url title (dateKey dateS) dateS desc tags cats seri pin
  let picked = filter (\p -> isInfix "en/posts/" (piUrl p) == en) infos
  return $ sortBy (comparing (Down . piDate)) picked

-- 首页排序：置顶文章在前（组内仍按日期倒序），其余按日期倒序
sortForHome :: [PostInfo] -> [PostInfo]
sortForHome infos =
  let (pinned, rest) = partition piPin infos
  in pinned ++ rest

-- 简易 partition
partition :: (a -> Bool) -> [a] -> ([a], [a])
partition p = foldr (\x (yes, no) -> if p x then (x:yes, no) else (yes, x:no)) ([], [])

loadPostInfos :: Compiler [PostInfo]
loadPostInfos = loadPostInfosFor False

-- Meta <-> String 编解码（tab 分隔，字段内去除换行）
encodeMeta :: Pandoc -> String
encodeMeta doc =
  encodeMetaWithTerms doc ([], [], []) (metaPin doc)

encodeMetaWithTerms :: Pandoc -> ([String], [String], [String]) -> Bool -> String
encodeMetaWithTerms doc (tags, cats, seri) pin =
  let m = getMeta doc
  in intercalate "\t"
       [ sanitize (metaString "title" m)
       , sanitize (metaString "date" m)
       , sanitize (metaString "description" m)
       , sanitize (intercalate "," tags)
       , sanitize (intercalate "," cats)
       , sanitize (intercalate "," seri)
       , if pin then "1" else "0"
       , sanitize (metaString "lastmod" m) ]
  where
    sanitize = map (\c -> if c == '\t' || c == '\n' then ' ' else c)

-- 从 meta 快照取 lastmod（第 8 个字段，缺失则空）
metaLastmodOf :: String -> String
metaLastmodOf s =
  case splitOn '\t' s of
    (_:_:_:_:_:_:_:lm:_) -> lm
    _                    -> ""

-- 从 Pandoc Meta 读取 pin 标志（支持 pin: true / pin: 1 / pin: yes）
metaPin :: Pandoc -> Bool
metaPin doc = truthyValue (metaString "pin" (getMeta doc))

-- 解析文章头部术语，兼容 Org 关键字与 Hugo YAML frontmatter
parseOrgTerms :: String -> ([String], [String], [String])
parseOrgTerms raw =
  ( collect "tags" "TAGS"
  , collect "categories" "CATEGORIES"
  , collect "series" "SERIES" )
  where
    lns = lines raw
    collect yamlKey orgKey = nub (orgVals orgKey ++ yamlVals yamlKey)

    -- Org: #+TAGS: a b c  或  #+TAGS[]: a b c
    orgVals key =
      let prefixes = [ "#+" ++ key ++ ":", "#+" ++ key ++ "[]:" ]
          vals = [ dropWhile (== ' ') (drop (length pfx) (dropWhile (== ' ') ln))
                 | ln <- lns, pfx <- prefixes, pfx `isPrefixOf` (dropWhile (== ' ') ln) ]
      in concatMap (filter (not . null) . wordsBy (== ' ')) vals

    -- YAML: tags: ["a", "b"]  或  tags: [a, b]  或  tags: a, b（仅限 frontmatter 内）
    yamlVals key =
      case [ ln | ln <- takeWhile (/= "---") (drop 1 (dropWhile (/= "---") lns))
                , (key ++ ":") `isPrefixOf` ln ] of
        (ln:_) -> parseYamlList (dropWhile (== ' ') (drop (length key + 1) ln))
        []     -> []

    parseYamlList v =
      let v' = dropWhile (`elem` ("[]" :: String)) (trimStr v)
          v'' = reverse (dropWhile (`elem` ("[]" :: String)) (reverse v'))
      in filter (not . null) . map (trimStr . dropQuotes) $ splitOn ',' v''

--------------------------------------------------------------------------------
-- 草稿标记（frontmatter 的 draft 字段）
--------------------------------------------------------------------------------

-- 真值约定：true / 1 / yes / on（pin 与 draft 共用）
truthyValue :: String -> Bool
truthyValue v =
  map toLower (dropQuotes (trimStr v)) `elem` ["true", "1", "yes", "on"]

dropQuotes :: String -> String
dropQuotes s =
  let t = trimStr s
  in if length t >= 2 && head t `elem` ['"', '\''] && last t == head t
       then init (tail t)
       else t

-- 直接从原始文本判断是否草稿（构建前的文件扫描用）
-- Markdown 看 YAML frontmatter；Org 只看文件头部的 #+DRAFT: 行
isDraftRaw :: Bool -> String -> Bool
isDraftRaw isOrg raw = any truthyValue (yamlValues ++ orgValues)
  where
    lns = map stripCR (lines (stripBOM raw))

    -- 兼容 BOM / CRLF / 前导空行
    stripBOM ('\xFEFF':rest) = rest
    stripBOM s               = s
    stripCR l = reverse (dropWhile (== '\r') (reverse l))

    -- YAML frontmatter：第一个非空行是 ---，读到下一个 --- 为止
    afterOpen = dropWhile (null . trimStr) lns
    yamlLines = case afterOpen of
      (l:_) | trimStr l == "---" -> takeWhile ((/= "---") . trimStr) (drop 1 afterOpen)
      _                          -> []
    yamlValues =
      [ firstToken (drop (length key) (trimStr ln))
      | ln <- yamlLines
      , isTopLevel ln
      , let key = "draft:"
      , key `isPrefixOf` trimStr ln ]
    -- 顶层字段不带缩进，排除嵌套的 draft:
    isTopLevel ln = case ln of
      (c:_) -> c /= ' ' && c /= '\t'
      []    -> False

    -- Org 元数据只在文件头部连续出现，正文代码块里的 #+DRAFT: 不算
    orgValues
      | not isOrg = []
      | otherwise =
          [ firstToken (drop (length pfx) (trimStr ln))
          | ln <- takeWhile isOrgHeader lns
          , let low = map toLower (trimStr ln)
          , pfx <- ["#+draft:"]
          , pfx `isPrefixOf` low ]
    isOrgHeader l =
      let t = trimStr l
      in null t || "#+" `isPrefixOf` t || "#" `isPrefixOf` t

    -- 去掉值前的空白与行尾注释（YAML 的 # 注释必须与值之间有空白）
    firstToken = takeWhile (not . isSpace) . dropWhile isSpace

isDraftFile :: FilePath -> IO Bool
isDraftFile fp =
  isDraftRaw (takeExtension fp == ".org") . T.unpack <$> TIO.readFile fp

-- 按分隔符切分（保留非空段）
wordsBy :: (Char -> Bool) -> String -> [String]
wordsBy p = filter (not . null) . splitWs
  where
    splitWs [] = [""]
    splitWs (c:cs)
      | p c       = "" : splitWs cs
      | otherwise = let (w:ws) = splitWs cs in (c:w) : ws

decodeMeta :: String -> (String, String, String, [String], [String], [String], Bool)
decodeMeta s =
  case splitOn '\t' s of
    (a:b:c:d:e:f:g:_) -> (a, b, c, splitList d, splitList e, splitList f, g == "1")
    (a:b:c:d:e:f:_)   -> (a, b, c, splitList d, splitList e, splitList f, False)
    _                 -> ("", "", "", ([] :: [String]), [], [], False)
  where splitList = filter (not . null) . splitOn ','

-- 从 Pandoc Meta 读取列表字段（兼容 MetaList / MetaInlines）
metaList :: T.Text -> Meta -> [String]
metaList k m = case lookupMeta k m of
  Just (MetaList xs)         -> mapMaybe metaToStr xs
  Just (MetaInlines ils)     -> [T.unpack (stringifyInlines ils)]
  Just (MetaString s)        -> [T.unpack s]
  _                          -> []
  where
    metaToStr (MetaString s)    = Just (T.unpack s)
    metaToStr (MetaInlines ils) = Just (T.unpack (stringifyInlines ils))
    metaToStr (MetaBlocks [Para ils]) = Just (T.unpack (stringifyInlines ils))
    metaToStr _                 = Nothing

splitOn :: Char -> String -> [String]
splitOn _ [] = [""]
splitOn d str =
  case break (== d) str of
    (a, [])      -> [a]
    (a, _:rest)  -> a : splitOn d rest

-- content 快照（已渲染 HTML），供 RSS 使用
loadContentBodies :: Compiler [(Identifier, String)]
loadContentBodies = do
  items <- loadAllSnapshots postSourcePattern "content"
  return [ (itemIdentifier i, itemBody i) | i <- items ]

-- 分页数量
numPages :: Int -> Int
numPages total = max 1 ((total + postsPerPage - 1) `div` postsPerPage)

-- 生成分页导航（绝对路径，首页 = /index.html，其余 /page/N/index.html）
renderPager :: String -> Int -> Int -> String
renderPager prefix cur total
  | total <= 1 = ""
  | otherwise =
      "<nav class=\"pagination\" aria-label=\"" ++ uiText en "uiPagination" ++ "\">"
      ++ prevLink ++ pageLinks ++ nextLink
      ++ "</nav>"
  where
    -- 中文站的 prefix 是空串，英文站是 "en/"
    en = not (null prefix)
    hrefFor n = if n == 1 then "/" ++ prefix ++ "index.html"
                else "/" ++ prefix ++ "page/" ++ show n ++ "/index.html"
    prevLink = if cur > 1
      then "<a class=\"page-link page-prev\" href=\"" ++ hrefFor (cur-1) ++ "\" rel=\"prev\" aria-label=\"" ++ uiText en "uiPrevPage" ++ "\">‹</a>"
      else ""
    nextLink = if cur < total
      then "<a class=\"page-link page-next\" href=\"" ++ hrefFor (cur+1) ++ "\" rel=\"next\" aria-label=\"" ++ uiText en "uiNextPage" ++ "\">›</a>"
      else ""
    pageLinks = concatMap link [1 .. total]
    link n
      | n == cur  = "<span class=\"page-link current\" aria-current=\"page\">" ++ show n ++ "</span>"
      | otherwise = "<a class=\"page-link\" href=\"" ++ hrefFor n ++ "\">" ++ show n ++ "</a>"

renderPostList :: Template -> [PostInfo] -> Compiler String
renderPostList = renderPostListP ""

renderPostListP :: String -> Template -> [PostInfo] -> Compiler String
renderPostListP prefix tpl infos = do
  rendered <- forM infos $ \p -> do
    let catsHtml = intercalate ", "
          [ "<a href=\"/" ++ prefix ++ "categories/" ++ slug c ++ ".html\">" ++ escHTML c ++ "</a>"
          | c <- piCategories p ]
        ctx = constField "url" ("/" ++ piUrl p)
           <> constField "title" (piTitle p)
           <> constField "date" (piDate p)
           <> constField "description" (piDesc p)
           <> (if null catsHtml then mempty else constField "categories" catsHtml)
           <> (if piPin p then constField "pin" "1" else mempty)
           <> uiContext (prefix == "en/")
    item <- applyTemplate tpl ctx =<< makeItem ("" :: String)
    return (itemBody item)
  return (concat rendered)

-- 计算文章 OG 分享图：正文首图对应生成的 1200x630 JPEG 社交卡片（绝对 URL），
-- 无首图则回退站点默认图。
-- 注意：图片始终发布在 /posts/<slug>/ 下（中英共用同一份图片与卡片），
-- 因此这里从源文件路径推导，而不是文章输出 URL（否则英文文章会指向不存在的 /en/... 路径）。
ogImageFor :: FilePath -> String -> String
ogImageFor srcFp raw =
  case firstLocalImage raw of
    Just _  -> siteBaseUrl ++ "/" ++ cardDirOf srcFp ++ "/og.jpg"
    Nothing -> siteBaseUrl ++ "/images/og-default.png"

-- 文章源文件 -> 规范的图片/卡片目录（去掉 content/ 前缀；en 与 zh 同目录）
cardDirOf :: FilePath -> String
cardDirOf fp = takeDirectory (dropPrefix "content/" fp)   -- posts/<slug>

-- 源文章的首张本地图片绝对路径（相对 content/posts/<slug>/ 目录）
firstLocalImagePath :: FilePath -> String -> Maybe FilePath
firstLocalImagePath srcFp raw =
  case firstLocalImage raw of
    Just rel ->
      let clean = if "./" `isPrefixOf` rel then drop 2 rel else rel
          dir = takeDirectory srcFp
      in Just (dir </> clean)
    Nothing -> Nothing

-- 生成 1200x630 的 JPEG 社交卡片（兼容不支持 webp 的社交平台）
makeSocialCardBytes :: FilePath -> IO ByteString.ByteString
makeSocialCardBytes src = withTempOutput "hakyll-ogcard.jpg" $ \tmp -> do
  -- 读进来后只留第一帧（-delete 1--1）：动图直接写成 JPEG 会被拆成 -0.jpg、-1.jpg 几个文件。
  -- 不用「源图[0]」的写法：加了方括号，文件名里的 %d 之类会被当成序列格式，反而读不到原图。
  -- 缩放到 1200x630 并裁切成 1.91:1，jpeg q85
  let args = [ src, "-delete", "1--1", "-resize", "1200x630^", "-gravity", "center",
               "-extent", "1200x630", "-quality", "85", tmp ]
  r <- tryMagick "magick" args
  ok <- case r of
    Right _ -> pure True
    Left _  -> do
      r2 <- tryMagick "convert" args
      case r2 of
        Right _ -> pure True
        Left e  -> do
          hPutStrLn stderr ("[warn] 生成社交卡片失败: " ++ src ++ " (" ++ e ++ ")")
          pure False
  if ok
    then do
      bs <- ByteString.readFile tmp
      -- 命令报了成功也要看写出来的文件：得是 1200x630 的 JPEG，不是就当作失败，回退原图
      case jpegSize bs of
        Just (1200, 630) -> pure bs
        other -> do
          let why = case other of
                Just (w, h) -> "写出的图是 " ++ show w ++ "x" ++ show h ++ "，不是 1200x630"
                Nothing | ByteString.null bs -> "ImageMagick 没有写出图片"
                        | otherwise          -> "写出的不是 JPEG"
          hPutStrLn stderr ("[warn] 生成社交卡片失败: " ++ src ++ " (" ++ why ++ ")")
          ByteString.readFile src
    else ByteString.readFile src
  where
    tryMagick bin a = do
      r <- try (readProcessWithExitCode bin a "") :: IO (Either IOException (ExitCode, String, String))
      pure $ case r of
        Left ex                   -> Left (show ex)
        Right (ExitSuccess, _, _) -> Right ()
        Right (_, _, err)         -> Left (if err == "" then bin ++ " 失败" else err)

-- JPEG 的宽、高：从文件头起逐段往后跳，读第一个 SOF 段（C0–CF，C4、C8、CC 除外）里记的尺寸。
-- 不是 JPEG、文件不完整，或者 SOF 之前就到了图像数据，都给 Nothing
jpegSize :: ByteString.ByteString -> Maybe (Int, Int)
jpegSize bs
  | ByteString.take 2 bs /= ByteString.pack [0xFF, 0xD8] = Nothing
  | otherwise = segment 2
  where
    total = ByteString.length bs
    byte i = fromIntegral (ByteString.index bs i) :: Int
    word i = byte i * 256 + byte (i + 1)
    -- i 指向标记前的 0xFF；标记后的两个字节是段长，段长把这两个字节也算在内
    segment i
      | i + 4 > total || byte i /= 0xFF = Nothing
      | m == 0xFF = segment (i + 1)                              -- 填充字节
      | m == 0x01 || (m >= 0xD0 && m <= 0xD7) = segment (i + 2)  -- 不带段长的标记
      | m >= 0xC0 && m <= 0xCF && m `notElem` [0xC4, 0xC8, 0xCC] =
          if i + 9 <= total then Just (word (i + 7), word (i + 5)) else Nothing
      | m == 0xD9 || m == 0xDA || word (i + 2) < 2 = Nothing
      | otherwise = segment (i + 2 + word (i + 2))
      where m = byte (i + 1)

-- 从 markdown/org 源找第一张本地位图
firstLocalImage :: String -> Maybe String
firstLocalImage raw =
  case [ c | c <- allLinks raw, isImg c, not (isRemote c) ] of
    (x:_) -> Just x
    []    -> Nothing
  where
    -- 收集所有 ![alt](url) 里的 url
    allLinks [] = []
    allLinks ('!':'[':rest) =
      let afterAlt = dropWhile (/= ']') rest
      in case afterAlt of
           (']':'(':r) ->
             let url = takeWhile (\c -> c /= ')' && c /= ' ' && c /= '"') r
             in url : allLinks (drop 1 (dropWhile (/= ')') r))
           _ -> allLinks rest
    allLinks (_:rest) = allLinks rest
    isImg c = any (`isInfix` map toLower c) [".png",".jpg",".jpeg",".webp"]
    isRemote c = ("http://" `isPrefixOf` c) || ("https://" `isPrefixOf` c) || ("//" `isPrefixOf` c)

escHTML :: String -> String
escHTML = concatMap (\c -> case c of
  '<' -> "&lt;"; '>' -> "&gt;"; '&' -> "&amp;"; '"' -> "&quot;"; _ -> [c])

-- 几个反复出现的 HTML 小组件，样式在 main.css 里同名的类上

-- 内联图标，引用页面里 SVG sprite 的 <symbol id="i-…">
iconSvg :: String -> String
iconSvg name =
  "<svg class=\"icon\" viewBox=\"0 0 24 24\" aria-hidden=\"true\"><use href=\"#i-" ++ name ++ "\"/></svg>"

-- 侧栏卡片：小标题加内容
railCard :: String -> String -> String
railCard title body =
  "<section class=\"rail-card\"><h2 class=\"rail-title\">" ++ title ++ "</h2>" ++ body ++ "</section>"

-- 文章元信息行里的一项：图标加文字
metaItemHtml :: String -> String -> String
metaItemHtml icon body = "<span class=\"meta-item\">" ++ iconSvg icon ++ body ++ "</span>"

-- 首页右侧栏：标签云 + 订阅
renderSidebar :: [PostInfo] -> String
renderSidebar = renderSidebarP ""

renderSidebarP :: String -> [PostInfo] -> String
renderSidebarP prefix infos =
  let counts = take 12 (termCounts piTags infos)
      tagsHtml = concatMap tagLi counts
      tagLi (t, n) =
        "<li><a href=\"/" ++ prefix ++ "tags/" ++ slug t ++ ".html\">#" ++ escHTML t
        ++ "<span class=\"rail-count\">" ++ show n ++ "</span></a></li>"
      -- 中文站的 prefix 是空串，英文站是 "en/"
      en = not (null prefix)
      lblTag = uiText en "uiTags"
      lblSub = uiText en "uiSubscribe"
      lblMail = uiText en "uiEmail"
  in "<aside class=\"side-rail\" aria-label=\"" ++ uiText en "uiSidebar" ++ "\">"
     ++ railCard lblTag ("<ul class=\"rail-tags\">" ++ tagsHtml ++ "</ul>")
     ++ railCard lblSub
          ( "<ul class=\"rail-links\">"
            ++ "<li><a href=\"/" ++ prefix ++ "index.xml\">" ++ iconSvg "rss" ++ "<span>RSS</span></a></li>"
            ++ "<li><a href=\"https://github.com/" ++ githubUser ++ "\" target=\"_blank\" rel=\"noopener noreferrer\">"
               ++ iconSvg "github" ++ "<span>GitHub</span></a></li>"
            ++ "<li><a href=\"mailto:" ++ authorEmail ++ "\">" ++ iconSvg "mail" ++ "<span>" ++ lblMail ++ "</span></a></li>"
            ++ "</ul>" )
     ++ "</aside>"

-- 归档列表：按年分组
renderArchive :: [PostInfo] -> String
renderArchive = renderArchiveP ""

renderArchiveP :: String -> [PostInfo] -> String
renderArchiveP _prefix infos = concatMap renderYear (groupByYear infos)
  where
    renderYear (year, ps) =
      "<section class=\"year-group\"><h2 class=\"year-title\">" ++ year ++ "</h2>"
      ++ "<ul class=\"archive-list\">"
      ++ concatMap item ps
      ++ "</ul></section>"
    item p = "<li><a href=\"/" ++ piUrl p ++ "\">" ++ esc (piTitle p) ++ "</a>"
          ++ "<time datetime=\"" ++ piDate p ++ "\">" ++ drop 5 (piDate p) ++ "</time></li>"
    esc = concatMap (\c -> case c of
             '<' -> "&lt;"; '>' -> "&gt;"; '&' -> "&amp;"; _ -> [c])
    groupByYear = foldr step []
    step p [] = [(take 4 (piDate p), [p])]
    step p acc@((y, ps):rest)
      | take 4 (piDate p) == y = (y, p : ps) : rest
      | otherwise             = (take 4 (piDate p), [p]) : acc

-- slug：把任意标题转成 URL 片段（保留中文，空格转 -）
slug :: String -> String
slug = map (\c -> if c == ' ' then '-' else c) . filter keep
  where keep c = c /= '/' && c /= '#' && c /= '?'

-- 首页/列表等中英成对、必然双语存在的页面：给定去语言前缀的相对路径，
-- 生成 zh-CN 与 en 两条 hreflang（例如 "posts.html" -> /posts.html 与 /en/posts.html）
fixedHreflang :: String -> String
fixedHreflang rel =
  let zhU = "/" ++ rel
      enU = "/en/" ++ rel
      link lang u = "<link rel=\"alternate\" hreflang=\"" ++ lang ++ "\" href=\""
                    ++ escXML (joinUrl siteBaseUrl u) ++ "\">"
  in link "zh-CN" zhU ++ "\n  " ++ link "en" enU

-- 为一种语言生成首页 / 分页 / RSS / 归档 / 分类法页面，页面上的文字都从 uiStrings 取
languageSite :: String -> Bool -> [String] -> [String] -> [String] -> Int -> Rules ()
languageSite prefix en eTags eCats eSeries postCount = do
  let siteT = if en then enSiteTitle else siteTitle
      allPostsLabel = uiText en "uiAllPosts"
      ctx = baseTemplateFor en
      lc  = langContext en
      pageTitle n = if n == 1 then siteT else uiTextN en "uiPageN" n
      homeHreflang =
        "<link rel=\"alternate\" hreflang=\"zh-CN\" href=\"" ++ escXML (joinUrl siteBaseUrl "/") ++ "\">\n  "
          ++ "<link rel=\"alternate\" hreflang=\"en\" href=\"" ++ escXML (joinUrl siteBaseUrl "/en/") ++ "\">"

  -- 首页
  create [fromFilePath (prefix ++ "index.html")] $ do
    route idRoute
    compile $ do
      infos <- sortForHome <$> loadPostInfosFor en
      itemTpl <- loadBody "templates/post-item.html"
      list <- renderPostListP prefix itemTpl (take postsPerPage infos)
      let pager = renderPager prefix 1 (numPages (length infos))
          sidebar = renderSidebarP prefix infos
      makeItem ""
        >>= loadAndApplyTemplate "templates/home.html"
              ( ctx <> constField "posts" list
             <> constField "pager" pager
             <> constField "sidebar" sidebar
             <> constField "hreflang" homeHreflang
             <> constField "title" siteT )
        >>= loadAndApplyTemplate "templates/default.html"
              (ctx <> constField "hreflang" homeHreflang
                   <> constField "jsonLd" (jsonLdBlock (siteJsonLd en))
                   <> constField "title" siteT)

  -- 分页
  forM_ [2 .. numPages postCount] $ \n -> create [fromFilePath (prefix ++ "page/" ++ show n ++ "/index.html")] $ do
    route idRoute
    compile $ do
      infos <- sortForHome <$> loadPostInfosFor en
      let total = numPages (length infos)
      if n > total
        then makeItem "" >>= loadAndApplyTemplate "templates/default.html"
               (ctx <> constField "title" siteT)
        else do
          itemTpl <- loadBody "templates/post-item.html"
          let chunk = take postsPerPage (drop ((n-1)*postsPerPage) infos)
              pager = renderPager prefix n total
              sidebar = renderSidebarP prefix infos
          list <- renderPostListP prefix itemTpl chunk
          let pageDesc = uiTextWith en "uiPageDesc" [("n", show n), ("site", siteT)]
          makeItem ""
            >>= loadAndApplyTemplate "templates/home.html"
                  ( ctx <> constField "posts" list
                 <> constField "pager" pager
                 <> constField "sidebar" sidebar
                 <> constField "description" pageDesc
                 <> constField "title" (pageTitle n) )
            >>= loadAndApplyTemplate "templates/default.html"
                  (constField "description" pageDesc <> ctx
                       <> constField "title" (pageTitle n))

  -- RSS
  create [fromFilePath (prefix ++ "index.xml")] $ do
    route idRoute
    compile $ do
      infos <- take 10 <$> loadPostInfosFor en
      bodies <- loadContentBodies
      makeItem (renderFeedFor en infos bodies)

  -- 归档
  create [fromFilePath (prefix ++ "posts.html")] $ do
    route idRoute
    compile $ do
      infos <- loadPostInfosFor en
      makeItem ""
        >>= loadAndApplyTemplate "templates/list.html"
              ( ctx <> constField "title" allPostsLabel
             <> constField "items" (renderArchiveP prefix infos) )
        >>= loadAndApplyTemplate "templates/default.html"
              (ctx <> constField "title" allPostsLabel
                   <> constField "hreflang" (fixedHreflang "posts.html"))

  -- 404 页：Cloudflare Pages 按目录就近找 404.html，/en/ 下的缺页用 en/404.html；nginx 见 default.conf
  create [fromFilePath (prefix ++ "404.html")] $ do
    route idRoute
    compile $ do
      let title404 = uiText en "uiNotFound"
          msg404 = uiText en "uiNotFoundText"
          bodyHtml = "<div class=\"list-page not-found\"><h1 class=\"page-title\">" ++ title404
            ++ "</h1><p>" ++ msg404 ++ "</p><p><a href=\"/" ++ prefix ++ "\">" ++ uiText en "uiBackHome"
            ++ "</a></p></div>"
      makeItem bodyHtml
        >>= loadAndApplyTemplate "templates/default.html"
              ( constField "description" msg404
             <> ctx
             <> constField "title" title404
             <> constField "noindex" "1" )

  -- 分类法
  taxonomyPages prefix en "tags" (uiText en "uiTags") piTags eTags
  taxonomyPages prefix en "categories" (uiText en "uiCategories") piCategories eCats
  taxonomyPages prefix en "series" (uiText en "uiSeries") piSeries eSeries

-- 生成某类 taxonomy 的总览页 + 每个 term 页
taxonomyPages :: String -> Bool -> String -> String -> (PostInfo -> [String]) -> [String] -> Rules ()
taxonomyPages prefix en dirName label extractor allTerms = do
  -- 总览页 <prefix>dir.html
  create [fromFilePath (prefix ++ dirName ++ ".html")] $ do
    route idRoute
    compile $ do
      infos <- loadPostInfosFor en
      let counts = termCounts extractor infos
          items  = concatMap (renderTermLink prefix dirName) counts
          body   = "<ul class=\"term-grid\">" ++ items ++ "</ul>"
      makeItem ""
        >>= loadAndApplyTemplate "templates/list.html"
              ( baseTemplateFor en <> constField "title" label
             <> constField "items" body )
        >>= loadAndApplyTemplate "templates/default.html"
              (baseTemplateFor en <> constField "title" label)
  -- 每个 term 单独页面
  forM_ allTerms $ \term -> create [fromFilePath (prefix ++ dirName ++ "/" ++ slug term ++ ".html")] $ do
    route idRoute
    compile $ do
      infos <- loadPostInfosFor en
      itemTpl <- loadBody "templates/post-item.html"
      let matched = filter (\p -> term `elem` extractor p) infos
          termTitle = uiTextWith en "uiTermTitle" [("label", label), ("term", term)]
      list <- renderPostListP prefix itemTpl matched
      makeItem ""
        >>= loadAndApplyTemplate "templates/list.html"
              ( baseTemplateFor en <> constField "title" termTitle
             <> constField "items" ("<div class=\"post-list\">" ++ list ++ "</div>") )
        >>= loadAndApplyTemplate "templates/default.html"
              (baseTemplateFor en <> constField "title" termTitle)


termCounts :: (PostInfo -> [String]) -> [PostInfo] -> [(String, Int)]
termCounts extractor infos =
  let pairs = [ (t, 1 :: Int) | p <- infos, t <- extractor p ]
      summed = foldr (\(t, n) acc ->
                 case lookup t acc of
                   Just _  -> map (\(k,v) -> if k == t then (k, v+n) else (k,v)) acc
                   Nothing -> (t, n) : acc) [] pairs
  in sortBy (comparing (Down . snd)) summed

renderTermLink :: String -> String -> (String, Int) -> String
renderTermLink prefix dirName (t, n) =
  "<li><a href=\"/" ++ prefix ++ dirName ++ "/" ++ slug t ++ ".html\">"
  ++ t ++ " <span class=\"term-count\">" ++ show n ++ "</span></a></li>"

-- RSS
renderFeed :: [PostInfo] -> [(Identifier, String)] -> String
renderFeed = renderFeedFor False

renderFeedFor :: Bool -> [PostInfo] -> [(Identifier, String)] -> String
renderFeedFor en infos bodies = unlines $
  [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
  , "<rss xmlns:atom=\"http://www.w3.org/2005/Atom\" version=\"2.0\"><channel>"
  , "<title>" ++ escXML (if en then enSiteTitle else siteTitle) ++ "</title>"
  , "<link>" ++ escXML (withSlash siteBaseUrl ++ (if en then "en/" else "")) ++ "</link>"
  , "<description>" ++ escXML feedDesc ++ "</description>"
  , "<language>" ++ (if en then "en" else "zh-CN") ++ "</language>"
  , "<managingEditor>" ++ escXML (authorEmail ++ " (" ++ authorName ++ ")") ++ "</managingEditor>"
  , "<webMaster>" ++ escXML (authorEmail ++ " (" ++ authorName ++ ")") ++ "</webMaster>"
  , "<generator>Hakyll</generator>"
  , "<lastBuildDate>" ++ rfc822 (case infos of (p:_) -> piRawDate p; [] -> "") ++ "</lastBuildDate>"
  , "<atom:link href=\"" ++ escXML (withSlash siteBaseUrl ++ (if en then "en/" else "") ++ "index.xml") ++ "\" rel=\"self\" type=\"application/rss+xml\" />"
  ] ++ concatMap entry infos ++
  [ "</channel></rss>" ]
  where
    feedDesc = if en
      then if null (cfgEnDesc siteConfig) then cfgDesc siteConfig else cfgEnDesc siteConfig
      else cfgDesc siteConfig
    bodyMap = map (\(i, b) -> (toFilePath i, b)) bodies
    entry p =
      let link = withSlash siteBaseUrl ++ piUrl p
          fullBody = stripCodeMarkup (lookupBody p bodyMap)
      in [ "<item>"
         , "<title>" ++ escXML (piTitle p) ++ "</title>"
         , "<link>" ++ escXML link ++ "</link>"
         , "<pubDate>" ++ rfc822 (piRawDate p) ++ "</pubDate>"
         , "<guid>" ++ escXML link ++ "</guid>"
         , "<description>" ++ escXML (if null fullBody then piDesc p else fullBody) ++ "</description>"
         , "</item>"
         ]

-- RSS 阅读器拿不到站点 CSS：代码块里的高亮 <span> 和行号锚点 <a href="#cbN-M"></a> 只会增加体积，
-- 这里去掉，只留纯文本。<pre> 里的代码已经转义过，出现的 "<" 只可能是标签。
stripCodeMarkup :: String -> String
stripCodeMarkup = outside
  where
    outside [] = []
    outside s@(c : cs)
      | "<pre" `isPrefixOf` s =
          let (tag, rest) = break (== '>') s
          in tag ++ take 1 rest ++ inside (drop 1 rest)
      | otherwise = c : outside cs
    inside [] = []
    inside s@(c : cs)
      | "</pre>" `isPrefixOf` s = "</pre>" ++ outside (drop 6 s)
      | "<span" `isPrefixOf` s || "</span>" `isPrefixOf` s = inside (drop 1 (dropWhile (/= '>') s))
      | "<a " `isPrefixOf` s
      , (_, _ : afterOpen) <- break (== '>') s
      , "</a>" `isPrefixOf` afterOpen = inside (drop 4 afterOpen)
      | otherwise = c : inside cs

escXML :: String -> String
escXML = concatMap escape
  where
    escape '<'  = "&lt;"
    escape '>'  = "&gt;"
    escape '&'  = "&amp;"
    escape '"'  = "&quot;"
    escape '\'' = "&#39;"
    escape c    = [c]

-- JSON 字符串转义（用于 <script type="application/ld+json">）
jsonStr :: String -> String
jsonStr s = "\"" ++ concatMap esc s ++ "\""
  where
    esc '"'  = "\\\""
    esc '\\' = "\\\\"
    esc '\n' = "\\n"
    esc '\r' = "\\r"
    esc '\t' = "\\t"
    -- 防止 </script> 或 < 等字符提前闭合脚本块
    esc '<'  = "\\u003c"
    esc '>'  = "\\u003e"
    esc '&'  = "\\u0026"
    esc c | fromEnum c < 0x20 = "\\u" ++ pad (showHex (fromEnum c))
          | otherwise         = [c]
    pad h = let h' = drop 2 h in replicate (4 - length h') '0' ++ h'
    showHex n = let digits = "0123456789abcdef"
                    go 0 acc = acc
                    go x acc = go (x `div` 16) (digits !! (x `mod` 16) : acc)
                in if n == 0 then "0" else go n ""

-- 包裹成 <script type="application/ld+json">…</script>
jsonLdBlock :: String -> String
jsonLdBlock body =
  "<script type=\"application/ld+json\">" ++ body ++ "</script>"

-- 文章页 BlogPosting 结构化数据
blogPostingJsonLd :: String -> String -> String -> String -> String
                  -> String -> String -> String -> [String] -> String
blogPostingJsonLd title desc url pubDate modDate image authorName authorUrl tags =
  "{" ++ intercalate ","
    [ "\"@context\":" ++ jsonStr "https://schema.org"
    , "\"@type\":" ++ jsonStr "BlogPosting"
    , "\"headline\":" ++ jsonStr title
    , "\"description\":" ++ jsonStr desc
    , "\"url\":" ++ jsonStr url
    , "\"mainEntityOfPage\":{\"@type\":\"WebPage\",\"@id\":" ++ jsonStr url ++ "}"
    , "\"image\":" ++ jsonStr image
    , "\"datePublished\":" ++ jsonStr pubDate
    , "\"dateModified\":" ++ jsonStr modDate
    , "\"author\":{\"@type\":\"Person\",\"name\":" ++ jsonStr authorName
        ++ ",\"url\":" ++ jsonStr authorUrl ++ "}"
    , "\"publisher\":{\"@type\":\"Organization\",\"name\":" ++ jsonStr siteTitle
        ++ ",\"logo\":{\"@type\":\"ImageObject\",\"url\":"
        ++ jsonStr (joinUrl siteBaseUrl "/images/logo-512.png") ++ "}}"
    , "\"keywords\":" ++ jsonArray tags
    ] ++ "}"

-- 站点首页 WebSite + Organization 结构化数据
siteJsonLd :: Bool -> String
siteJsonLd en =
  let home = withSlash siteBaseUrl ++ (if en then "en/" else "")
      name = if en then enSiteTitle else siteTitle
      desc = siteDescFor en
  in "{" ++ intercalate ","
    [ "\"@context\":" ++ jsonStr "https://schema.org"
    , "\"@type\":" ++ jsonStr "WebSite"
    , "\"name\":" ++ jsonStr name
    , "\"url\":" ++ jsonStr home
    , "\"description\":" ++ jsonStr desc
    , "\"inLanguage\":" ++ jsonStr (if en then "en" else "zh-CN")
    , "\"publisher\":{\"@type\":\"Organization\",\"name\":" ++ jsonStr siteTitle
        ++ ",\"logo\":{\"@type\":\"ImageObject\",\"url\":"
        ++ jsonStr (joinUrl siteBaseUrl "/images/logo-512.png") ++ "}"
        ++ ",\"url\":" ++ jsonStr (joinUrl siteBaseUrl "/") ++ "}"
    ] ++ "}"

-- JSON 字符串数组
jsonArray :: [String] -> String
jsonArray xs = "[" ++ intercalate "," (map jsonStr xs) ++ "]"

-- 用文章目录（去掉扩展名后）匹配 content 快照的 identifier
lookupBody :: PostInfo -> [(String, String)] -> String
lookupBody p bodyMap =
  let target = dropExt ("content/" ++ piUrl p)   -- content/posts/xxx/index
  in case [ b | (fp, b) <- bodyMap, dropExt fp == target ] of
       (b:_) -> b
       []    -> ""
  where
    dropExt = reverse . dropWhile (/= '.') . reverse

withSlash :: String -> String
withSlash s = if not (null s) && last s == '/' then s else s ++ "/"

-- 生成 sitemap.xml：静态页 + 文章页（带 lastmod）
renderSitemap :: [String] -> [(String, String)] -> String
renderSitemap staticUrls posts = unlines $
  [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
  , "<urlset xmlns=\"http://www.sitemaps.org/schemas/sitemap/0.9\">"
  ] ++ concatMap urlEntry uniquePosts
    ++ concatMap staticEntry (dedupOn id staticUrls)
    ++ [ "</urlset>" ]
  where
    -- 用 url 去重（中英文章 URL 已各自唯一）
    uniquePosts = dedupOn fst [ (u, d) | (u, d) <- posts, not (null u) ]
    loc u = escXML (joinUrl siteBaseUrl u)
    urlEntry (u, d)
      | null d    = [ "  <url><loc>" ++ loc u ++ "</loc></url>" ]
      | otherwise = [ "  <url><loc>" ++ loc u ++ "</loc><lastmod>" ++ escXML d ++ "</lastmod></url>" ]
    staticEntry u = [ "  <url><loc>" ++ loc u ++ "</loc></url>" ]

-- 拼接 baseUrl 与相对路径，避免出现双斜杠（baseUrl 末尾与 path 开头只保留一个 /）
joinUrl :: String -> String -> String
joinUrl base path =
  let b = if not (null base) && last base == '/' then init base else base
      p = if not (null path) && head path == '/' then path else '/' : path
  in b ++ p

-- 按 key 去重，保留首次出现
dedupOn :: Eq b => (a -> b) -> [a] -> [a]
dedupOn key = go []
  where
    go _ [] = []
    go seen (x:xs)
      | key x `elem` seen = go seen xs
      | otherwise         = x : go (key x : seen) xs

-- robots.txt：允许全部抓取并指向 sitemap
renderRobots :: String -> String
renderRobots sitemapUrl = unlines
  [ "User-agent: *"
  , "Allow: /"
  , ""
  , "Sitemap: " ++ sitemapUrl
  ]

-- 语言切换按钮的目标：对端语言版本会被构建时直接指向它，否则回到对端首页
langSwitchFor :: Set.Set String -> FilePath -> Bool -> String
langSwitchFor builtUrls srcFp en
  | Set.member route builtUrls = "/" ++ dropIndexHtml route
  | otherwise                  = if en then "/" else "/en/"
  where
    isPost  = "content/posts/" `isPrefixOf` srcFp
    fn      = takeFileName srcFp
    otherFn = if en then replaceFirst ".en." "." fn else replaceFirst "." ".en." fn
    route   = (if isPost then postUrlOf else pageUrlOf) (takeDirectory srcFp </> otherFn)
    dropIndexHtml r = if "index.html" `isSuffixOf` r then take (length r - length ("index.html" :: String)) r else r
    replaceFirst needle repl hay =
      let (pre, post) = T.breakOn (T.pack needle) (T.pack hay)
      in if T.null post then hay else T.unpack pre ++ repl ++ T.unpack (T.drop (length needle) post)

-- 中英对照的 hreflang：根据源文件推算出另一语言的源路径与 URL，
-- 仅当对端确实会被构建（存在于 builtUrls）时才输出，避免指向 404。
-- 返回可直接插进 <head> 的若干 <link> 片段。
altLangHtml :: Set.Set String -> FilePath -> String
altLangHtml builtUrls srcFp
  | not isAlternatable = ""
  | null present       = ""
  | otherwise          = intercalate "\n  " (map linkOf present)
  where
    isPost = "content/posts/" `isPrefixOf` srcFp
    isAlternatable = isPost || takeExtension srcFp `elem` [".org", ".md"]

    zhFp  = dropLang srcFp
    enFp  = addLang srcFp
    urlOf = if isPost then postUrlOf else pageUrlOf

    zhUrl = if Set.member (urlOf zhFp) builtUrls then Just (urlOf zhFp) else Nothing
    enUrl = if Set.member (urlOf enFp) builtUrls then Just (urlOf enFp) else Nothing

    linkOf (lang, u) =
      "<link rel=\"alternate\" hreflang=\"" ++ lang ++ "\" href=\""
        ++ escXML (withSlash siteBaseUrl ++ u) ++ "\">"

    present =
      case (zhUrl, enUrl) of
        (Just zh, Just en) -> [("zh-CN", zh), ("en", en)]
        _                  -> []

    -- 去掉 .en 得到中文源: x/index.en.md -> x/index.md
    dropLang fp =
      let dir = takeDirectory fp
          fn  = takeFileName fp
      in dir </> replaceInfix ".en." "." fn
    -- 加上 .en 得到英文源: x/index.md -> x/index.en.md
    addLang fp =
      let dir = takeDirectory fp
          fn  = takeFileName fp
      in dir </> (if ".en." `isInfix` fn then fn else replaceInfix "." ".en." fn)

    replaceInfix needle repl hay =
      case breakOn needle hay of
        Just (pre, post) -> pre ++ repl ++ post
        Nothing          -> hay
    breakOn needle hay = go "" hay
      where
        go _ [] = Nothing
        go acc s@(c:cs)
          | needle `isPrefixOf` s = Just (reverse acc, drop (length needle) s)
          | otherwise             = go (c:acc) cs

-- 把 ISO/日期串转成 RFC822（RSS pubDate）
rfc822 :: String -> String
rfc822 raw =
  case parseRaw of
    Just s  -> s
    Nothing -> fallback
  where
    -- 支持 2024-12-31T10:36:21+08:00 与 2024-12-31
    parseRaw =
      let iso = "%Y-%m-%dT%H:%M:%S%z"
          isoZ = "%Y-%m-%dT%H:%M:%SZ"
          day = "%Y-%m-%d"
          fmt = "%a, %d %b %Y %H:%M:%S %z"
      in firstJust
           [ fmap (formatTime defaultTimeLocale fmt)
               (parseTimeM True defaultTimeLocale iso raw :: Maybe ZonedTime)
           , fmap (formatTime defaultTimeLocale fmt)
               (parseTimeM True defaultTimeLocale isoZ raw :: Maybe UTCTime)
           , fmap (formatTime defaultTimeLocale fmt)
               (parseTimeM True defaultTimeLocale day raw :: Maybe UTCTime)
           ]
    fallback = take 10 raw
    firstJust xs = case filter (/= Nothing) xs of
                     (Just x:_) -> Just x
                     _          -> Nothing



--------------------------------------------------------------------------------
-- Pandoc 读取：md 与 org 分流
--------------------------------------------------------------------------------

readPandocAny :: Compiler (Item Pandoc)
readPandocAny = do
  ident <- getUnderlying
  bodyItem <- getResourceString
  let body0 = itemBody bodyItem
      isOrg = takeExtension (toFilePath ident) == ".org"
      isEn  = ".en." `isInfix` takeFileName (toFilePath ident)
      body  = if isOrg then body0 else normalizeLists (preprocessShortcodes isEn body0)
      opts  = defaultHakyllReaderOptions
                { readerExtensions = disableExtension Ext_implicit_figures
                                       (readerExtensions defaultHakyllReaderOptions) }
      res | isOrg     = runPure $ readOrg opts (T.pack body)
          | otherwise = runPure $ readMarkdown opts (T.pack body)
  let imgBase = imageBaseFor (toFilePath ident)
  case res of
    Left err  -> fail $ "Pandoc 解析失败 (" ++ toFilePath ident ++ "): " ++ show err
    Right doc -> makeItem (transformOrg isEn imgBase doc)

-- 图片引用的绝对基础路径：content/posts/x/index.md -> /posts/x/
imageBaseFor :: FilePath -> String
imageBaseFor fp =
  let rest = dropPrefix "content/" fp
      dir  = takeDirectory rest
  in "/" ++ dir ++ "/"

--------------------------------------------------------------------------------
-- Hugo shortcode → 原生 Markdown 预处理（admonition / mermaid / rawhtml）
--------------------------------------------------------------------------------

-- 围栏代码块里的内容原样保留：文章里拿短代码举例时不能被转换
preprocessShortcodes :: Bool -> String -> String
preprocessShortcodes en = unlines . go Nothing . lines
  where
    go _ [] = []
    go (Just fence) (l:ls)
      | closesFence fence l = l : go Nothing ls
      | otherwise           = l : go (Just fence) ls
    go Nothing (l:ls)
      | Just fence <- opensFence l = l : go (Just fence) ls
      | Just admonition <- parseAdmonitionOpen l =
          let (inner, rest) = splitAtTag "/admonition" ls
          in admonitionToMd en admonition inner ++ go Nothing rest
      | isOpenTag "mermaid" l =
          let (inner, rest) = splitAtTag "/mermaid" ls
          in ("```mermaid" : inner ++ ["```"]) ++ go Nothing rest
      | isOpenTag "rawhtml" l =
          let (inner, rest) = splitAtTag "/rawhtml" ls
          in ("```{=html}" : inner ++ ["```"]) ++ go Nothing rest
      | otherwise = l : go Nothing ls

-- 围栏代码块的开头：(围栏字符, 围栏长度)
opensFence :: String -> Maybe (Char, Int)
opensFence l = case dropWhile (== ' ') l of
  s@(c:_)
    | c == '`' || c == '~'
    , (fence, info) <- span (== c) s
    , length fence >= 3
    , c == '~' || '`' `notElem` info -> Just (c, length fence)
  _ -> Nothing

-- 围栏代码块的结尾：同一种字符，不比开头短，这一行没有别的内容
closesFence :: (Char, Int) -> String -> Bool
closesFence (c, n) l =
  let s = trimStr l in length s >= n && all (== c) s

containsTag :: String -> String -> Bool
containsTag tag l = (tag `isInfix` l)

-- 收集到闭合标签为止的内容（不含闭合行），并跳过闭合行本身
splitAtTag :: String -> [String] -> ([String], [String])
splitAtTag tag = go []
  where
    go acc [] = (reverse acc, [])
    go acc (x:xs)
      | containsTag tag x = (reverse acc, xs)   -- 丢弃闭合行
      | otherwise         = go (x:acc) xs

-- 判断某行是否为 {{< name >}} 开标签
-- 在「段落行紧跟列表项」处插空行，兼容 Hugo goldmark 的宽松列表
-- 跳过代码围栏内、YAML frontmatter、标题、表格
normalizeLists :: String -> String
normalizeLists input = unlines (reverse (go False False Nothing [] (lines input)))
  where
    -- 倒序处理以便用「上一行」= 已处理序列的头
    go _ _ _ acc [] = acc
    go inFence inYaml prev acc (l:ls)
      | isYamlBoundary l && not inFence =
          go inFence (not inYaml) (Just l) (l:acc) ls
      | isFence l =
          go (not inFence) inYaml (Just l) (l:acc) ls
      | inFence || inYaml =
          go inFence inYaml (Just l) (l:acc) ls
      | isListLine l && needsBreak prev =
          go inFence inYaml (Just l) (l:"" :acc) ls   -- 先放当前行，再放空行
      | otherwise =
          go inFence inYaml (Just l) (l:acc) ls

    isYamlBoundary l = trimStr l == "---"
    isFence l = let t = trimStr l in take 3 t == "```" || take 3 t == "~~~"

    isListLine l = case dropWhile (== ' ') l of
      ('-':' ':_) -> True
      ('*':' ':_) -> True
      ('+':' ':_) -> True
      xs -> isOrdered xs
    isOrdered xs =
      let (digits, rest) = span (\c -> c >= '0' && c <= '9') xs
      in not (null digits) && case rest of
           ('.':' ':_) -> True
           _           -> False

    -- 上一行是否属于「段落文本」（需要在其后插空行）
    needsBreak Nothing = False
    needsBreak (Just p) =
      let t = trimStr p
      in not (null t)
         && take 3 t /= "```" && take 3 t /= "~~~"
         && not (isListLine p)
         && not ("|" `isInfix` t && "|" `isSuffixOfTrim` t) -- 表格行
         && not ("#" `isPrefixOfTrim` t)
         && t /= "---"

    isSuffixOfTrim suf str = suf `isSuffixOfStr` trimStr str
    isPrefixOfTrim pfx str = pfx `isPrefixOfStr` trimStr str
    isSuffixOfStr suf str = drop (length str - length suf) str == suf
    isPrefixOfStr pfx str = take (length pfx) str == pfx

isOpenTag :: String -> String -> Bool
isOpenTag name l =
  let t = trimStr l
  in t == ("{{< " ++ name ++ " >}}")
     || t == ("{{% " ++ name ++ " %}}")
     || ((("{{< " ++ name) `isPrefixOf` t) && ((name ++ ">}}") `isInfix` t))

-- 短代码形式的提示框：外壳作为原始 HTML 原样输出，中间的内容照常按 Markdown 解析
admonitionToMd :: Bool -> (String, String, Bool) -> [String] -> [String]
admonitionToMd en (typ, title, open) inner =
  [ "", "```{=html}", admonitionOpenHtml en typ title open, "```", "" ]
  ++ inner
  ++ [ "", "```{=html}", admonitionCloseHtml open, "```", "" ]

-- 提示框的开头：{{< admonition type "title" open >}} 或
-- {{< admonition type=.. title=".." open=.. >}}。
-- 返回 (类型, 标题, 是否展开)；没写标题时标题为空串，由 admonitionOpenHtml 按类型补上
parseAdmonitionOpen :: String -> Maybe (String, String, Bool)
parseAdmonitionOpen line
  | tagOpen `isPrefixOf` t, startsArgs rest =
      Just ( if null typ then "note" else typ
           , arg "title" 1
           , map toLower (arg "open" 2) /= "false" )
  | otherwise = Nothing
  where
    t = trimStr line
    tagOpen = "{{< admonition" :: String
    rest = drop (length tagOpen) t
    -- 排除 {{< admonitionfoo 这样只是开头相同的名字
    startsArgs s = case s of
      []    -> True
      (c:_) -> isSpace c || ">}}" `isPrefixOf` s
    args = shortcodeArgs rest
    -- 命名参数优先，没有时取第 n 个位置参数
    arg :: String -> Int -> String
    arg name n =
      case [ v | (k, v) <- args, k == name ] ++ drop n [ v | (k, v) <- args, null k ] of
        (v:_) -> v
        []    -> ""
    typ = map toLower (filter isAlphaNumC (arg "type" 0))

-- 短代码的参数，读到 >}} 为止：按空白分开，双引号里的空白不分；
-- name=value 得到 (name, value)，单独的值名字为空
shortcodeArgs :: String -> [(String, String)]
shortcodeArgs = map named . tokens
  where
    tokens :: String -> [String]
    tokens s = case dropWhile isSpace s of
      [] -> []
      s' | ">}}" `isPrefixOf` s' -> []
         | otherwise -> let (tok, rest) = token False s' in tok : tokens rest
    token :: Bool -> String -> (String, String)
    token _ [] = ([], [])
    token quoted s@(c:cs)
      | c == '"' = keep c (token (not quoted) cs)
      | not quoted && (isSpace c || ">}}" `isPrefixOf` s) = ([], s)
      | otherwise = keep c (token quoted cs)
    keep c (tok, rest) = (c : tok, rest)
    named :: String -> (String, String)
    named tok = case break (== '=') tok of
      (name, _ : value) | not (null name), all isAlpha name -> (name, dropQuotes value)
      _ -> ("", dropQuotes tok)

trimStr :: String -> String
trimStr = dropWhile (== ' ') . reverse . dropWhile (== ' ') . reverse

isPrefixOf :: String -> String -> Bool
isPrefixOf p s = take (length p) s == p

-- Org 自定义块 → admonition / mermaid；图片 → webp + lightbox
transformOrg :: Bool -> String -> Pandoc -> Pandoc
transformOrg en base =
  walk (transformImg base) . walk (concatMap (transformBlock en) :: [Block] -> [Block])

transformImg :: String -> Inline -> Inline
transformImg base (Image attr alt (srcT, title))
  | isLocalRaster src =
      let cleanSrc = if "./" `isPrefixOf` src then drop 2 src else src
          webp = base ++ dropExtension cleanSrc ++ ".webp"
          orig = base ++ cleanSrc
      in RawInline "html" (T.pack $
           "<img src=\"" ++ webp ++ "\" "
           ++ "data-original=\"" ++ orig ++ "\" "
           ++ "alt=\"" ++ escAttr (T.unpack (stringifyInlines alt)) ++ "\" "
           ++ "loading=\"lazy\" decoding=\"async\">")
  | otherwise = Image attr alt (srcT, title)
  where
    src = T.unpack srcT
    escAttr = concatMap (\c -> case c of
      '"' -> "&quot;"; '<' -> "&lt;"; '>' -> "&gt;"; '&' -> "&amp;"; _ -> [c])
transformImg _ i = i

isLocalRaster :: String -> Bool
isLocalRaster src =
  let remote = ("http://" `isPrefixOf` src) || ("https://" `isPrefixOf` src)
               || ("//" `isPrefixOf` src) || ("data:" `isPrefixOf` src)
  in not remote
       && any (`isInfix` map toLower src) [".png", ".jpg", ".jpeg", ".webp"]

-- ./x.png -> ./x.webp
toWebpSrc :: String -> String
toWebpSrc src = dropExtension src ++ ".webp"

-- 一个块可能展开成几个（提示框 = 开头标记 + 原来的内容 + 结尾标记），所以返回列表
transformBlock :: Bool -> Block -> [Block]
transformBlock en (Div (ident, classes, kvs) bs) =
  case (extractAdmonition classes, extractMermaid classes) of
    (Just typ, _) ->
      -- Org 的 #+BEGIN_NOTE、Markdown 的 ::: note。内容留在文档里和正文一起渲染，
      -- 里面的代码块才会接着正文编号，不会出现重复的 id
      [ RawBlock "html" (T.pack (admonitionOpenHtml en typ "" True)) ]
      ++ bs
      ++ [ RawBlock "html" (T.pack (admonitionCloseHtml True)) ]
    (_, Just _) ->
      [ RawBlock "html" (T.pack $ "<pre class=\"mermaid\">\n" ++ blocksToHtml bs ++ "\n</pre>") ]
    _ -> [ Div (ident, classes, kvs) bs ]
transformBlock _ (CodeBlock (ident, classes, kvs) code)
  | any (\c -> map toLower (T.unpack c) == "mermaid") classes =
      -- 源码转义后再放进页面。Mermaid 读的是元素的 innerHTML 并自己解码；不转义的话
      -- 源码里的 <br/> 会变成真的换行元素，main.js 存下来供切换主题时重绘的文本里就没有它了
      [ RawBlock "html" (T.pack $ "<pre class=\"mermaid\">\n" ++ escHTML (T.unpack code) ++ "\n</pre>") ]
  | otherwise = [ CodeBlock (ident, map highlightName classes, kvs) code ]
transformBlock _ b = [b]

-- 代码块的语言名里，高亮器（skylighting）不认识、但有同一种语法的，换成它认识的名字
highlightName :: T.Text -> T.Text
highlightName c = case T.toLower c of
  "shell" -> "bash"
  "hcl"   -> "terraform"
  _       -> c

extractAdmonition :: [T.Text] -> Maybe String
extractAdmonition cs =
  case [ lc c | c <- cs, lc c `elem` map fst admonitionKinds ] of
    (t:_) -> Just t
    []    -> Nothing
  where lc = map toLower . T.unpack

extractMermaid :: [T.Text] -> Maybe String
extractMermaid cs
  | any (\c -> map toLower (T.unpack c) == "mermaid") cs = Just "mermaid"
  | otherwise                                            = Nothing

-- 提示框的类型：图标（default.html 里图标集的 id）和没写标题时用的标题（中、英）
admonitionKinds :: [(String, (String, String, String))]
admonitionKinds =
  [ ("note",      ("i-pencil",         "笔记", "Note"))
  , ("abstract",  ("i-list",           "摘要", "Abstract"))
  , ("info",      ("i-info",           "信息", "Info"))
  , ("tip",       ("i-lightbulb",      "提示", "Tip"))
  , ("success",   ("i-check-circle",   "成功", "Success"))
  , ("question",  ("i-help-circle",    "问题", "Question"))
  , ("warning",   ("i-alert-triangle", "警告", "Warning"))
  , ("failure",   ("i-x-circle",       "失败", "Failure"))
  , ("danger",    ("i-alert-octagon",  "危险", "Danger"))
  , ("bug",       ("i-bug",            "缺陷", "Bug"))
  , ("example",   ("i-list",           "示例", "Example"))
  , ("quote",     ("i-quote",          "引用", "Quote"))
  , ("important", ("i-alert-circle",   "重要", "Important"))
  , ("caution",   ("i-alert-triangle", "注意", "Caution")) ]

-- 提示框的外壳，到内容区的开头为止。open 为 False 时用 <details>，默认收起。
-- 图标写明宽高：RSS 阅读器里没有站点的样式，不写的话它会按默认尺寸撑出一大块空白
admonitionOpenHtml :: Bool -> String -> String -> Bool -> String
admonitionOpenHtml en typ title open =
  "<" ++ box ++ " class=\"admonition admonition-" ++ typ ++ "\">\n"
  ++ "<" ++ bar ++ " class=\"admonition-title\">"
  ++ "<svg class=\"icon\" viewBox=\"0 0 24 24\" width=\"18\" height=\"18\" aria-hidden=\"true\">"
  ++ "<use href=\"#" ++ icon ++ "\"/></svg>"
  ++ "<span>" ++ shown ++ "</span></" ++ bar ++ ">\n"
  ++ "<div class=\"admonition-content\">"
  where
    (box, bar) = if open then ("div", "div") else ("details", "summary") :: (String, String)
    (icon, zhTitle, enTitle) =
      fromMaybe ("i-info", "提示", "Note") (lookup typ admonitionKinds)
    shown
      | not (null title) = inlineMarkdownHtml title
      | en               = escHTML enTitle
      | otherwise        = escHTML zhTitle

admonitionCloseHtml :: Bool -> String
admonitionCloseHtml open = "</div>\n" ++ (if open then "</div>" else "</details>")

-- 作者写的提示框标题按行内 Markdown 渲染成 HTML：引号、撇号的写法和正文一致，也能用行内代码。
-- $ 按字面处理（标题里的 $HOME 不是公式）。解析出来不是单独一段行内内容时（比如以 # 开头）
-- 当作纯文本
inlineMarkdownHtml :: String -> String
inlineMarkdownHtml s =
  case runPure (readMarkdown opts (T.pack s)) of
    Right (Pandoc _ [Para ils])  -> render ils
    Right (Pandoc _ [Plain ils]) -> render ils
    _                            -> escHTML s
  where
    opts = defaultHakyllReaderOptions
             { readerExtensions = disableExtension Ext_tex_math_dollars
                                    (readerExtensions defaultHakyllReaderOptions) }
    render ils =
      case runPure (writeHtml5String htmlWriterOptions (Pandoc nullMeta [Plain ils])) of
        Right t -> reverse (dropWhile (== '\n') (reverse (T.unpack t)))
        Left _  -> escHTML s

-- HTML 输出选项：公式输出为 \( \) / \[ \] 定界的 TeX 源码，由 main.js 的 KaTeX auto-render 渲染。
-- pandoc 默认的 PlainMath 会把公式转成近似 HTML，KaTeX 就无从渲染了。
htmlWriterOptions :: WriterOptions
htmlWriterOptions = defaultHakyllWriterOptions { writerHTMLMathMethod = MathJax "" }

-- 正文是否用到公式（决定是否加载 KaTeX）
hasMathIn :: Pandoc -> Bool
hasMathIn = not . null . query isMath
  where
    isMath (Math _ _) = [()]
    isMath _          = []

blocksToHtml :: [Block] -> String
blocksToHtml bs =
  case runPure $ writeHtml5String htmlWriterOptions (Pandoc nullMeta bs) of
    Right t -> T.unpack t
    Left _  -> ""

renderHtml :: Item Pandoc -> Compiler (Item String)
renderHtml item =
  case runPure $ writeHtml5String htmlWriterOptions (itemBody item) of
    Left err  -> fail ("HTML 输出失败: " ++ show err)
    Right txt -> makeItem (T.unpack txt)

itemSetBody :: a -> Item b -> Item a
itemSetBody = fmap . const

-- 系列导航：同系列文章列表，当前文章高亮
-- 文章页标签/分类区块
renderTerms :: String -> String -> [String] -> String
renderTerms = renderTermsP ""

renderTermsP :: String -> String -> String -> [String] -> String
renderTermsP prefix dirName label ts
  | null ts = ""
  | otherwise =
      "<div class=\"post-" ++ dirName ++ "\">"
      ++ iconSvg (if dirName == "tags" then "tag" else "folder")
      ++ "<span class=\"post-terms-label\">" ++ label ++ "</span>"
      ++ concatMap link ts
      ++ "</div>"
  where
    link t = "<a href=\"/" ++ prefix ++ dirName ++ "/" ++ slug t ++ ".html\">#"
             ++ escHTML t ++ "</a>"

renderSeriesNav :: Bool -> String -> String -> [PostInfo] -> String
renderSeriesNav en series curUrl infos =
  let members = filter (elem series . piSeries) infos
  in if length members <= 1 then ""
     else "<details class=\"series-nav\" open><summary><span class=\"series-label\">" ++ uiText en "uiSeries" ++ " &mdash; "
       ++ esc series ++ "</span></summary><ol class=\"series-list\">"
       ++ concatMap (li curUrl) members ++ "</ol></details>"
  where
    li cur p =
      "<li>" ++ (if piUrl p == cur
                   then "<span class=\"current\" aria-current=\"page\">" ++ esc (piTitle p) ++ "</span>"
                   else "<a href=\"/" ++ esc (piUrl p) ++ "\">" ++ esc (piTitle p) ++ "</a>")
      ++ "</li>"
    esc = concatMap (\c -> case c of
      '<' -> "&lt;"; '>' -> "&gt;"; '&' -> "&amp;"; '"' -> "&quot;"; _ -> [c])

-- 文章页底部的上一篇 / 下一篇：同语言，按发布日期；上一篇是更早的一篇
renderPostNav :: Bool -> String -> [PostInfo] -> String
renderPostNav en curUrl infos =
  case break ((== curUrl) . piUrl) infos of
    (_, []) -> ""
    (newer, _ : older) ->
      let link cls rel lbl p =
            "<a class=\"" ++ cls ++ "\" href=\"/" ++ escHTML (piUrl p) ++ "\" rel=\"" ++ rel ++ "\">"
            ++ "<span class=\"post-nav-label\">" ++ lbl ++ "</span>"
            ++ "<span class=\"post-nav-title\">" ++ escHTML (piTitle p) ++ "</span></a>"
          links = map (link "post-nav-prev" "prev" (uiText en "uiPrevPost")) (take 1 older)
               ++ map (link "post-nav-next" "next" (uiText en "uiNextPost")) (take 1 (reverse newer))
      in if null links then ""
         else "<nav class=\"post-nav\" aria-label=\"" ++ uiText en "uiPostNav" ++ "\">"
              ++ concat links ++ "</nav>"

-- 相关文章：同语言，排除当前文章和同系列文章（系列导航里已经列出）；
-- 按共享标签 x2 + 共享分类打分，取前 4 篇，同分时新文章优先
renderRelated :: Bool -> String -> [PostInfo] -> String
renderRelated en curUrl infos =
  case filter ((== curUrl) . piUrl) infos of
    [] -> ""
    (cur : _) ->
      let shared f p = length (filter (`elem` f cur) (f p))
          score p = 2 * shared piTags p + shared piCategories p
          sameSeries p = any (`elem` piSeries cur) (piSeries p)
          ranked = sortBy (comparing (\(s, p) -> (Down s, Down (piDate p))))
                     [ (score p, p) | p <- infos, piUrl p /= curUrl, not (sameSeries p) ]
          picked = take 4 [ p | (s, p) <- ranked, s > 0 ]
          item p = "<li><a href=\"/" ++ escHTML (piUrl p) ++ "\">" ++ escHTML (piTitle p) ++ "</a>"
                   ++ "<time datetime=\"" ++ escHTML (piDate p) ++ "\">" ++ escHTML (piDate p) ++ "</time></li>"
      in if null picked then ""
         else "<aside class=\"related-posts\" aria-labelledby=\"related-posts-title\">"
              ++ "<h2 class=\"related-title\" id=\"related-posts-title\">" ++ uiText en "uiRelated" ++ "</h2>"
              ++ "<ul class=\"related-list\">" ++ concatMap item picked ++ "</ul></aside>"

--------------------------------------------------------------------------------
-- 目录：给 heading 加 id 并生成嵌套 TOC
--------------------------------------------------------------------------------

-- 收集 heading (level, id, text)，首个出现时赋 id（保留已有 id）
-- 先把正文标题统一降级，保证正文最浅标题是 h2（页面 h1 留给文章标题）
addHeadingIds :: Pandoc -> (Pandoc, String)
addHeadingIds doc =
  let doc0 = normalizeHeadings doc
      (doc', heads) = assignIds doc0
  in (doc', buildToc heads)

-- 正文标题规范化：若最浅标题 < 2，则整体上移，使最浅一级变 h2；否则不动
normalizeHeadings :: Pandoc -> Pandoc
normalizeHeadings doc@(Pandoc _ blocks) =
  case minLevel blocks of
    Just l | l < 2 -> walk (shiftUp (2 - l)) doc
    _              -> doc
  where
    minLevel = foldr step Nothing
    step (Header lvl _ _) acc = Just (maybe lvl (min lvl) acc)
    step _ acc = acc
    shiftUp delta (Header lvl attr ils) = Header (min 6 (lvl + delta)) attr ils
    shiftUp _ b = b

assignIds :: Pandoc -> (Pandoc, [(Int, String, String)])
assignIds (Pandoc m blocks) =
  let (blocks', heads) = walkBlocks 0 blocks
  in (Pandoc m blocks', heads)
  where
    walkBlocks _ [] = ([], [])
    walkBlocks cnt (Header lvl (i, cs, kv) ils : rest) =
      let text = T.unpack (stringifyInlines ils)
          ident = if T.null i then T.pack (uniqueId cnt (slugify text)) else i
          (rest', acc') = walkBlocks (cnt + 1) rest
      in (Header lvl (ident, cs, kv) ils : rest',
          (lvl, T.unpack ident, text) : acc')
    walkBlocks cnt (b : rest) =
      let (rest', acc') = walkBlocks cnt rest
      in (b : rest', acc')

uniqueId :: Int -> String -> String
uniqueId cnt base =
  let b = if null base then "section" else base
  in if cnt == 0 then b else b ++ "-" ++ show cnt

-- 简化 slug：保留中文与字母数字，其余转空白，空格转 -
slugify :: String -> String
slugify s =
  let ws = words (map (\c -> if isAlphaNumC c || isCJK c then c else ' ') s)
  in dropTrailingDash (concatMap (++ "-") ws)
  where
    dropTrailingDash x = if not (null x) && last x == '-' then init x else x

isAlphaNumC :: Char -> Bool
isAlphaNumC c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || isDigit c

isCJK :: Char -> Bool
isCJK c = c >= '\x4e00' && c <= '\x9fff'

-- 目录：二级标题一层，三级标题嵌在它所属的二级标题下面。main.css 里目录的缩进、字重
-- 和「当前小节所在的章节」高亮都是按嵌套列表写的（.toc-content ul ul）。
-- 前面没有二级标题可挂的三级标题，和二级标题并列
buildToc :: [(Int, String, String)] -> String
buildToc heads
  | null visible = ""
  | otherwise = "<nav class=\"toc\"><ul>" ++ sections visible ++ "</ul></nav>"
  where
    visible = [ h | h@(l, _, _) <- heads, l >= 2 && l <= 3 ]
    sections [] = ""
    sections (h@(l, _, _) : rest)
      | l == 2, (subs@(_:_), rest') <- span isSub rest =
          "<li>" ++ link h ++ "<ul>" ++ concatMap item subs ++ "</ul></li>" ++ sections rest'
      | otherwise = item h ++ sections rest
    isSub (l, _, _) = l == 3
    item h = "<li>" ++ link h ++ "</li>"
    link (_, i, t) = "<a href=\"#" ++ esc i ++ "\">" ++ esc t ++ "</a>"
    esc = concatMap (\c -> case c of
      '<' -> "&lt;"; '>' -> "&gt;"; '&' -> "&amp;"; '"' -> "&quot;"; _ -> [c])

--------------------------------------------------------------------------------
-- Pandoc Meta → Context
--------------------------------------------------------------------------------

pandocContext :: Item Pandoc -> Compiler (Context String)
pandocContext item =
  let meta    = getMeta (itemBody item)
      isEnItem = ".en." `isInfix` takeFileName (toFilePath (itemIdentifier item))
      title   = metaString "title" meta
      date    = dateKey (metaString "date" meta)
      lastmod = dateKey (metaString "lastmod" meta)
      desc    = metaString "description" meta
      -- 仅在更新时间晚于发布日期时生成「更新于」片段（空串则不输出）
      updatedHtml
        | not (null lastmod) && lastmod /= date =
            metaItemHtml "pencil" (uiText isEnItem "uiUpdated" ++ " <time datetime=\"" ++ lastmod ++ "\">" ++ lastmod ++ "</time>")
        | otherwise = ""
      bodyText = T.unpack (stringifyInlines (allInlines (itemBody item)))
      wc       = wordCountOf bodyText
      minutes  = max 1 ((wc + 227) `div` 228)
      statsHtml =
        metaItemHtml "clock" (uiTextN isEnItem "uiReadingTime" minutes)
        ++ metaItemHtml "file-text" (uiTextN isEnItem "uiWordCount" wc)
      -- 文章自带 description 优先（Hakyll 的 <> 为左优先），否则由调用方的 baseTemplateFor 提供
      descField = if null desc then mempty else constField "description" desc
  in pure $ descField
       <> constField "title" title
       <> constField "date" date
       <> constField "lastmod" lastmod
       -- post.html 把它直接当 HTML 输出，所以先转义
       <> optField "subtitle" (escHTML (metaString "subtitle" meta))
       <> constField "updatedMeta" updatedHtml
       <> constField "statsMeta" statsHtml

getMeta :: Pandoc -> Meta
getMeta (Pandoc m _) = m

metaString :: T.Text -> Meta -> String
metaString k m = case lookupMeta k m of
  Just (MetaString s)          -> T.unpack s
  Just (MetaInlines ils)       -> T.unpack (stringifyInlines ils)
  Just (MetaBlocks [Para ils]) -> T.unpack (stringifyInlines ils)
  Just (MetaBool b)            -> if b then "true" else "false"
  _                            -> ""

-- 取整个文档的所有 Inline 文本（跳过代码块内容，避免把代码算进字数）
allInlines :: Pandoc -> [Inline]
allInlines (Pandoc _ blocks) = concatMap blockInlines blocks
  where
    blockInlines (Para ils)      = ils
    blockInlines (Plain ils)     = ils
    blockInlines (Header _ _ ils) = ils
    blockInlines (LineBlock lss)  = concatMap id lss
    blockInlines (BlockQuote bs)  = concatMap blockInlines bs
    blockInlines (BulletList xs)  = concatMap (concatMap blockInlines) xs
    blockInlines (OrderedList _ xs) = concatMap (concatMap blockInlines) xs
    blockInlines (DefinitionList xs) = concatMap defInlines xs
    blockInlines (Div _ bs)       = concatMap blockInlines bs
    blockInlines _                = []
    defInlines (term, defs) = term ++ concatMap (concatMap blockInlines) defs

-- 字数：CJK 字符逐个计，连续拉丁字母/数字算 1 词
wordCountOf :: String -> Int
wordCountOf = go 0 False
  where
    go n _ [] = n
    go n inWord (c:cs)
      | isCJK c           = go (n + 1) False cs
      | isAlphaNumASCII c = go n True cs
      | otherwise         = go (if inWord then n + 1 else n) False cs
    isAlphaNumASCII c =
      (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || isDigit c

-- 行内元素的纯文本（目录项、图片 alt、摘要、字数都从这里取字）。
-- 英文引号在 pandoc 里是一个包着内容的 Quoted 节点，漏掉它的话引号里的字会整段消失
stringifyInlines :: [Inline] -> T.Text
stringifyInlines = T.concat . map go
  where go (Str t)       = t
        go Space         = " "
        go SoftBreak     = " "
        go LineBreak     = " "
        go (Emph xs)     = stringifyInlines xs
        go (Strong xs)   = stringifyInlines xs
        go (Underline xs)   = stringifyInlines xs
        go (Strikeout xs)   = stringifyInlines xs
        go (Superscript xs) = stringifyInlines xs
        go (Subscript xs)   = stringifyInlines xs
        go (SmallCaps xs)   = stringifyInlines xs
        go (Quoted SingleQuote xs) = "\8216" <> stringifyInlines xs <> "\8217"
        go (Quoted DoubleQuote xs) = "\8220" <> stringifyInlines xs <> "\8221"
        go (Cite _ xs)   = stringifyInlines xs
        go (Span _ xs)   = stringifyInlines xs
        go (Code _ t)    = t
        go (Link _ xs _) = stringifyInlines xs
        go _             = ""

-- 从 "<2024-03-28 Thu>" / "2024-03-28T..." 等日期串提取 YYYY-MM-DD
dateKey :: String -> String
dateKey s =
  let cleaned = map (\c -> if isDigit c || c == '-' then c else ' ') s
      chunks  = words cleaned
  in case filter isDateToken chunks of
       (d:_) -> d
       []    -> take 10 s
  where
    isDateToken t =
      length t >= 10
        && all isDigit [ t!!0, t!!1, t!!2, t!!3 ]
        && t !! 4 == '-'
        && t !! 7 == '-'
        && all isDigit [ t!!5, t!!6, t!!8, t!!9 ]

--------------------------------------------------------------------------------
-- Context
--------------------------------------------------------------------------------

baseTemplate :: Context String
baseTemplate = baseTemplateFor False

baseTemplateFor :: Bool -> Context String
baseTemplateFor en =
     bodyField "body"
  <> urlField "url"
  <> constField "siteBaseUrl" siteBaseUrl
  <> constField "authorName" authorName
  <> constField "authorEmail" authorEmail
  <> constField "authorLink" authorLink
  <> constField "githubUser" (cfgGithub siteConfig)
  <> constField "utterancesRepo" (cfgUtterances siteConfig)
  <> optField "googleSiteVerification" googleVerification
  <> optField "googleAnalyticsId" googleAnalyticsId
  <> constField "description" siteDesc
  <> constField "ogImage" (withSlash siteBaseUrl ++ "images/og-default.png")
  <> assetUrlField
  <> langContext en
  where
    siteDesc = siteDescFor en

-- 模板里的 $assetUrl("css/main.css")$ 输出 /css/main.css?v=<内容版本号>。版本号来自 rules 里 version "v"
-- 那条规则：文件一改地址就变，浏览器和 CDN 不会拿旧缓存配新页面。路径不在那条规则里时构建直接报错。
assetUrlField :: Context a
assetUrlField = functionField "assetUrl" $ \args _ -> case args of
  [path] -> do
    v <- loadBody (setVersion (Just "v") (fromFilePath path))
    pure ("/" ++ path ++ "?v=" ++ v)
  _ -> fail "assetUrl 只接受一个参数：资源路径，比如 \"css/main.css\""

-- 内容版本号：FNV-1a 64 位哈希的前 10 位十六进制，只用来区分同一个文件的不同版本
contentVersion :: LBS.ByteString -> String
contentVersion = take 10 . hex . LBS.foldl' step 0xcbf29ce484222325
  where
    step :: Word64 -> Word8 -> Word64
    step acc byte = (acc `xor` fromIntegral byte) * 0x100000001b3
    hex w = [ "0123456789abcdef" !! fromIntegral ((w `shiftR` s) .&. 0xf) | s <- [60, 56 .. 0] ]

-- 站点描述（按语言，英文缺省回退中文）
siteDescFor :: Bool -> String
siteDescFor en
  | en        = let ede = cfgEnDesc siteConfig in if null ede then cfgDesc siteConfig else ede
  | otherwise = cfgDesc siteConfig

-- 仅在非空时提供该字段，便于模板用 $if$ 判断（Hakyll 把空串视为真）
optField :: String -> String -> Context String
optField k v = if null v then mempty else constField k v

-- 语言相关字段（覆盖中文默认）：标题、html lang、导航前缀、语言切换目标
langContext :: Bool -> Context String
langContext en =
     constField "siteTitle" (if en then enSiteTitle else siteTitle)
  <> constField "htmlLang" (if en then "en" else "zh-CN")
  <> (if en then constField "isEn" "1" else mempty)
  <> constField "navPrefix" (if en then "/en" else "")
  <> constField "langSwitchUrl" (if en then "/" else "/en/")
  <> constField "langSwitchLabel" (if en then "简体中文" else "English")
  <> constField "langSwitchLang" (if en then "zh-CN" else "en")
  <> uiContext en

-- 界面文案（中 / 英）：模板里用 $uiXxx$ 引用，英文页不再出现中文按钮、标签和提示
uiContext :: Bool -> Context String
uiContext en = mconcat [ constField k (if en then e else z) | (k, z, e) <- uiStrings ]

-- 在 Haskell 里拼 HTML 时取界面文字，和模板里的 $uiXxx$ 用同一张表
uiText :: Bool -> String -> String
uiText en key = case [ if en then e else z | (k, z, e) <- uiStrings, k == key ] of
  (s : _) -> s
  []      -> key

-- 带占位符的文案：表里用 {名字} 占位（比如「约 {n} 分钟」「{label}：{term}」），这里换成给定的值；
-- 没给值的占位符原样保留。uiExpand 里的 {n} 是代码行数，由 main.js 在浏览器里替换。
uiTextWith :: Bool -> String -> [(String, String)] -> String
uiTextWith en key vars = go (uiText en key)
  where
    go ('{' : rest)
      | (nm, '}' : after) <- break (== '}') rest
      , Just val <- lookup nm vars = val ++ go after
    go (c : rest) = c : go rest
    go []         = []

-- 只有一个数字 {n} 的常见情况
uiTextN :: Bool -> String -> Int -> String
uiTextN en key n = uiTextWith en key [("n", show n)]

uiStrings :: [(String, String, String)]
uiStrings =
  [ ("uiSkipToContent", "跳到正文", "Skip to content")
  , ("uiMainNav", "主导航", "Main")
  , ("uiMenu", "菜单", "Menu")
  , ("uiToggleTheme", "切换主题", "Toggle theme")
  , ("uiToggleLayout", "切换布局", "Toggle layout")
  , ("uiLayoutFull", "铺满全屏", "Full width")
  , ("uiLayoutDefault", "默认布局", "Default width")
  , ("uiBackToTop", "返回顶部", "Back to top")
  , ("uiExpand", "展开（共 {n} 行）", "Expand ({n} lines)")
  , ("uiCollapse", "收起", "Collapse")
  , ("uiCopyCode", "复制代码", "Copy code")
  , ("uiCopied", "已复制", "Copied")
  , ("uiCopyFailed", "复制失败", "Copy failed")
  , ("uiCloseImage", "关闭图片", "Close image")
  , ("uiImagePreview", "图片预览", "Image preview")
  , ("uiDiagramLoading", "图表加载中…", "Loading diagram…")
  , ("uiDiagramFailed", "图表无法显示，下面是它的源码。", "This diagram couldn't be displayed. Its source is shown below.")
  , ("uiPublished", "发布于", "Published")
  , ("uiUpdated", "更新于", "Updated")
  , ("uiReadingTime", "约 {n} 分钟", "{n} min read")
  , ("uiWordCount", "{n} 字", "{n} words")
  , ("uiContents", "目录", "Contents")
  , ("uiComments", "评论", "Comments")
  , ( "uiCommentsNoscript"
    , "请启用 JavaScript 以查看由 <a href=\"https://utteranc.es/\">Utterances</a> 驱动的评论。"
    , "Enable JavaScript to see the comments, powered by <a href=\"https://utteranc.es/\">Utterances</a>." )
  , ("uiPinned", "置顶", "Pinned")
  , ("uiFiledUnder", "收录于", "Filed under")
  , ("uiReadMore", "阅读更多", "Read more")
  , ("uiRelated", "相关文章", "Related posts")
  , ("uiPostNav", "文章导航", "Post navigation")
  , ("uiPrevPost", "上一篇", "Previous")
  , ("uiNextPost", "下一篇", "Next")
  , ("uiSeries", "系列", "Series")
  , ("uiSidebar", "侧栏", "Sidebar")
  , ("uiTags", "标签", "Tags")
  , ("uiSubscribe", "订阅", "Subscribe")
  , ("uiEmail", "邮件", "Email")
  , ("uiPagination", "分页", "Pagination")
  , ("uiPrevPage", "上一页", "Previous page")
  , ("uiNextPage", "下一页", "Next page")
  , ("uiPageN", "第 {n} 页", "Page {n}")
  -- 列表页、分类法页和 404 页
  , ("uiAllPosts", "所有文章", "All Posts")
  , ("uiCategories", "分类", "Categories")
  , ("uiTermTitle", "{label}：{term}", "{label}: {term}")
  , ("uiPageDesc", "第 {n} 页：{site} — 全部文章", "Page {n} of {site} — all posts")
  , ("uiNotFound", "页面未找到", "Page not found")
  , ( "uiNotFoundText"
    , "你访问的页面不存在，可能已被移动或删除。"
    , "The page you requested does not exist. It may have been moved or deleted." )
  , ("uiBackHome", "返回首页", "Back to home")
  ]

--------------------------------------------------------------------------------
-- 路由：content/posts/<slug>/index.{md,org} -> posts/<slug>/index.html
--------------------------------------------------------------------------------

postRoute :: Routes
postRoute = customRoute $ \ident -> postUrlOf (toFilePath ident)

-- 文章源文件 -> 输出 URL（纯函数，供 sitemap / hreflang 复用）
postUrlOf :: FilePath -> String
postUrlOf fp =
  let rest = dropPrefix "content/posts/" fp
      dir  = takeDirectory rest
      fname = takeFileName rest
      en   = ".en." `isInfix` fname
      base = if en then "index" else takeBaseName fname
      prefix = if en then "en/posts/" else "posts/"
  in prefix ++ dir ++ "/" ++ base ++ ".html"

isInfix :: String -> String -> Bool
isInfix needle hay =
  any (isPrefixOf needle) (tails hay)
  where
    tails [] = [[]]
    tails s@(_:xs) = s : tails xs
    isPrefixOf p s = take (length p) s == p

dropPrefix :: String -> String -> String
dropPrefix p s
  | take (length p) s == p = drop (length p) s
  | otherwise              = s

-- 独立页面：content/<path> -> <path>.html（去掉 content/ 前缀与源扩展名）
pageRoute :: Routes
pageRoute = customRoute $ \ident -> pageUrlOf (toFilePath ident)

-- 独立页面源文件 -> 输出 URL（纯函数）
pageUrlOf :: FilePath -> String
pageUrlOf fp =
  let rest = dropPrefix "content/" fp
      fname = takeFileName rest
      dir   = takeDirectory rest
      en    = ".en." `isInfix` fname
      base  = takeBaseName fname
      -- 英文页放到 en/ 下：about/index.en.md -> en/about/index.html
      outDir = if en then (if dir == "." then "en" else "en/" ++ dir) else dir
      -- base 可能是 index.en（因为 takeBaseName 取首个点前的部分），重新算
      outBase = if en then takeWhile (/= '.') fname else base
  in (if outDir == "." then "" else outDir ++ "/") ++ outBase ++ ".html"

-- 文章图片：content/posts/<dir>/<file> -> posts/<dir>/<file>
postImageRoute :: Routes
postImageRoute = customRoute $ \ident ->
  dropPrefix "content/" (toFilePath ident)

-- webp 变体目标：同目录，扩展名改 .webp
webpDest :: FilePath -> String
webpDest fp =
  dropExtension (dropPrefix "content/" fp) ++ ".webp"

-- 用 ImageMagick 生成 webp 展示图字节（>1400 缩到 1400，q82）
-- 兼容 ImageMagick 7（magick）与 6（convert）
makeWebpBytes :: FilePath -> IO ByteString.ByteString
makeWebpBytes src = withTempOutput "hakyll-webp.webp" $ \tmp -> do
  let args = [ src, "-resize", "1400x>", "-quality", "82", tmp ]
  r <- tryMagick "magick" args
  ok <- case r of
    Right _ -> pure True
    Left _  -> do
      r2 <- tryMagick "convert" args
      case r2 of
        Right _ -> pure True
        Left e  -> do
          hPutStrLn stderr ("[warn] ImageMagick 失败，回退原图: " ++ src ++ " (" ++ e ++ ")")
          pure False
  if ok
    then do
      bs <- ByteString.readFile tmp
      -- 报了成功、临时文件却是空的（比如多帧的图被拆成几个文件写出）：当作失败，回退原图
      if ByteString.null bs
        then do
          hPutStrLn stderr ("[warn] ImageMagick 没有写出图片，回退原图: " ++ src)
          ByteString.readFile src
        else pure bs
    -- 回退：直接用原图字节（保留原扩展名内容，浏览器多能识别）
    else ByteString.readFile src
  where
    tryMagick bin a = do
      r <- try (readProcessWithExitCode bin a "") :: IO (Either IOException (ExitCode, String, String))
      pure $ case r of
        Left ex            -> Left (show ex)
        Right (ExitSuccess, _, _) -> Right ()
        Right (_, _, err)  -> Left (if err == "" then bin ++ " 失败" else err)

-- ImageMagick 的输出先写进临时文件：每次调用单独建一个（openTempFile 保证不重名），读完就删。
-- 同时跑的几份构建各用各的文件，不会读到别人写了一半的图。
withTempOutput :: String -> (FilePath -> IO a) -> IO a
withTempOutput fileName act = do
  tmpDir <- getTemporaryDirectory
  (tmpPath, h) <- openTempFile tmpDir fileName
  hClose h
  act tmpPath `finally` (try (removeFile tmpPath) :: IO (Either IOException ()))

--------------------------------------------------------------------------------
-- Hakyll 配置
--------------------------------------------------------------------------------

config :: Configuration
config = defaultConfiguration
  { destinationDirectory = "public"
  , previewHost          = "127.0.0.1"
  , previewPort          = 1313
  }
