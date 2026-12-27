{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
-- | Minimal definitions for writing presentation slides with miso.
--
-- A deck is a list of t'Slide's.  'runSlides' turns it into a miso
-- application that shows one slide at a time, scaled to fit the window
-- at a 16:9 aspect ratio.
--
-- ==== Quick start
--
-- @
-- {\-\# LANGUAGE OverloadedStrings \#-\}
-- import Miso.Slides
--
-- main :: IO ()
-- main = 'runSlides'
--   [ 'bookmark' \'0\' $ 'titleSlide' "My Talk" "A subtitle"
--   , 'slide' "First point"
--       [ 'bullets' ["one", "two", 'para' ["three, with ", 'em' "emphasis"]] ]
--   , 'slide' "Some code"
--       [ 'codeLines' ["main :: IO ()", "main = putStrLn \\"hello\\""] ]
--   ]
-- @
--
-- ==== Keyboard and touch controls
--
--   * __Next slide:__ Right, Down, Space, Enter, PageDown (or swipe left)
--   * __Previous slide:__ Left, Up, Backspace, PageUp (or swipe right)
--   * __First / last slide:__ Home / End
--   * __Jump to bookmark @c@:__ key @c@, @\'0\'@–@\'9\'@ or @\'a\'@–@\'z\'@ (see 'bookmark')
--   * __Back from bookmark jump:__ @B@ (Shift+B)
--   * __Fullscreen on/off:__ @F@ (Shift+F; @Esc@ also exits)
--   * __Laser pointer on/off:__ @P@ (Shift+P, see "Miso.Slides.Pointer")
--
-- For diagrams (flow charts, bit-field layouts, and SVG application graphs),
-- see "Miso.Slides.Diagram".
module Miso.Slides
  ( -- * Slides
    Slide (..)
  , Html
  , slide
  , titleSlide
  , titleSlideWith
  , author
  , bookmark
    -- * Block content
  , para
  , bullets
  , numbered
  , codeBlock
  , codeLines
  , image
  , sizedImage
  , columns
  , table
    -- * Inline content
  , em
  , strong
  , tt
  , link
    -- * Running a deck
  , runSlides
  , slidesApp
  , Model
  , Action (..)
  ) where

import           Control.Monad          (unless, void, when)
import           Data.Maybe             (fromMaybe)
import           Miso                   hiding (body, go)
import           Miso.CSS               (styleInline_)
import qualified Miso.FFI               as FFI
import qualified Miso.Html              as H
import qualified Miso.Html.Property     as P
import           Miso.JSON              (withArray, withObject, (.:))
import           Miso.Subscription.Util (createSub)

import           Miso.Slides.Pointer (pointer, pointerCSS)

-----------------------------------------------------------------------------
-- Slides

-- | The opaque state of a running slide deck (used by 'slidesApp').
data Model = Model
  { slideIndex :: Int                     -- ^ the slide shown, from 0
  , swipeFrom  :: Maybe (Double, Double)  -- ^ where a one-finger touch started
  , jumpedFrom :: [Int]                   -- ^ where bookmark jumps came from, latest first
  } deriving (Eq)

-- | Navigation and input actions handled by 'slidesApp'.
data Action
  = Next                           -- ^ advance to the next slide (clamped at the end)
  | Prev                           -- ^ go back to the previous slide (clamped at 0)
  | First                          -- ^ jump to the first slide
  | Last                           -- ^ jump to the last slide
  | GoTo Int                       -- ^ jump to a 0-based slide index (clamped to valid bounds)
  | Bookmark Char                  -- ^ jump to the slide tagged with this bookmark key
  | Back                           -- ^ return to the slide before the latest bookmark jump
  | Fullscreen                     -- ^ toggle browser fullscreen mode
  | TouchStart [(Double, Double)]  -- ^ active touch positions @(clientX, clientY)@ on touch start
  | TouchEnd [(Double, Double)]    -- ^ lifted touch positions @(clientX, clientY)@ on touch end
  | NoOp                           -- ^ do nothing
  deriving (Show, Eq)

-- | Slide content.  'View' has a 'Data.String.IsString' instance, so with
-- @OverloadedStrings@ a string literal can be used directly as 'Html', and
-- any element from @Miso.Html@ can be mixed with the helpers in this module.
type Html = View () () Model Action

-- | A single slide in a deck.
--
-- Usually constructed with 'slide', 'titleSlide', or 'titleSlideWith', and
-- optionally annotated with 'bookmark'.
data Slide = Slide
  { slideLayout    :: MisoString  -- ^ CSS class added to the slide container (e.g., @"content"@ or @"title"@)
  , slideContent   :: [Html]      -- ^ elements rendered inside the slide
  , slideBookmarks :: [Char]      -- ^ bookmark keys (@\'0\'@–@\'9\'@, @\'a\'@–@\'z\'@) that jump to this slide
  }

-- | An ordinary content slide with a heading (rendered as @\<h2\>@) and a body.
-- Uses the @"content"@ CSS layout class.
slide :: MisoString  -- ^ slide heading
      -> [Html]      -- ^ body elements
      -> Slide
slide title body = Slide "content" (H.h2_ [] [text title] : body) []

-- | A centered title slide with a large heading (@\<h1\>@) and a subtitle.
-- Pass @""@ for the subtitle to omit subtitle text.  Uses the @"title"@ CSS
-- layout class.
titleSlide :: MisoString  -- ^ main title
           -> MisoString  -- ^ subtitle
           -> Slide
titleSlide title sub = titleSlideWith [] title sub []

-- | Like 'titleSlide', with extra elements placed above the title (e.g., a
-- logo via 'sizedImage') and below the subtitle (e.g., 'author' or a
-- "Miso.Slides.Diagram" diagram).
--
-- @
-- 'titleSlideWith'
--   [ 'sizedImage' "3em" "logo.svg" ]
--   "My Talk"
--   "A subtitle"
--   [ 'author' "Jane Doe" ]
-- @
titleSlideWith :: [Html]      -- ^ elements shown above the title
               -> MisoString  -- ^ main title
               -> MisoString  -- ^ subtitle
               -> [Html]      -- ^ elements shown below the subtitle
               -> Slide
titleSlideWith above title sub below =
  Slide "title" (above ++ H.h1_ [] [text title] : H.p_ [P.class_ "subtitle"] [text sub] : below) []

-- | Tag a slide with a bookmark key (@\'0\'@–@\'9\'@ or @\'a\'@–@\'z\'@).
--
-- Pressing that key jumps straight to the slide and records the previous slide
-- on a history stack; pressing Shift+B pops the stack and jumps back.
-- Multiple bookmarks may be attached to the same slide by composing
-- 'bookmark'.  If two slides share a bookmark key, the first one wins.
bookmark :: Char -> Slide -> Slide
bookmark c s = s { slideBookmarks = c : slideBookmarks s }

-- | Render an author line (@\<p class="author"\>@), typically placed in the
-- @below@ section of 'titleSlideWith'.
author :: MisoString -> Html
author s = H.p_ [P.class_ "author"] [text s]

-----------------------------------------------------------------------------
-- Content

-- | A paragraph (@\<p\>@) containing inline elements, e.g.:
--
-- @
-- 'para' ["Read more in ", 'tt' "Miso.Slides", " or ", 'em' "try the demo", "."]
-- @
para :: [Html] -> Html
para = H.p_ []

-- | An unordered bulleted list (@\<ul\>@), one @\<li\>@ per element.
bullets :: [Html] -> Html
bullets = H.ul_ [] . map (H.li_ [] . pure)

-- | An ordered numbered list (@\<ol\>@), one @\<li\>@ per element.
numbered :: [Html] -> Html
numbered = H.ol_ [] . map (H.li_ [] . pure)

-- | A preformatted block of code (@\<pre\>\<code\>@).
-- See 'codeLines' when writing multi-line snippets as a list of strings.
codeBlock :: MisoString -> Html
codeBlock s = H.pre_ [] [H.code_ [] [text s]]

-- | A preformatted block of code, given as a list of lines joined with
-- newlines.
codeLines :: [MisoString] -> Html
codeLines = codeBlock . mconcat . go
  where
    go []       = []
    go [l]      = [l]
    go (l : ls) = l : "\n" : go ls

-- | An image (@\<img\>@) given its URL.  Scales to fit the slide width (capped
-- at 60% of the slide height).  When building with @miso@, place static files
-- in @static/@ and reference them by filename.
image :: MisoString -> Html
image url = H.img_ [P.src_ url]

-- | An image with an explicit CSS height (e.g., @"3em"@ or @"40%"@) and URL,
-- preserving its aspect ratio.
sizedImage :: MisoString  -- ^ CSS @height@ value (e.g., @"3em"@)
           -> MisoString  -- ^ image URL
           -> Html
sizedImage h url = H.img_ [P.src_ url, P.class_ "sized", styleInline_ ("height: " <> h)]

-- | Lay out groups of elements as side-by-side columns of equal width.
columns :: [[Html]] -> Html
columns = H.div_ [P.class_ "columns"] . map (H.div_ [P.class_ "column"])

-- | A table with an optional header row and a list of body rows.
--
-- Pass @[]@ for the header row to omit @\<thead\>@.  The first cell of each
-- body row is styled bold by default.
table :: [Html]    -- ^ header cells (empty for no header)
      -> [[Html]]  -- ^ body rows
      -> Html
table hdr rows = H.table_ [] (thead ++ [H.tbody_ [] (map (row H.td_) rows)])
  where
    thead | null hdr  = []
          | otherwise = [H.thead_ [] [row H.th_ hdr]]
    row cell = H.tr_ [] . map (cell [] . pure)

-- | Emphasized (italic) inline text (@\<em\>@).
em :: MisoString -> Html
em s = H.em_ [] [text s]

-- | Strong (bold) inline text (@\<strong\>@).
strong :: MisoString -> Html
strong s = H.strong_ [] [text s]

-- | Monospace inline code (@\<code\>@).
tt :: MisoString -> Html
tt s = H.code_ [] [text s]

-- | A hyperlink (@\<a href=...\>@): @link url label@.
link :: MisoString  -- ^ target URL (@href@)
     -> MisoString  -- ^ visible link text
     -> Html
link url s = H.a_ [P.href_ url] [text s]

-----------------------------------------------------------------------------
-- Running

-- | Run a deck of slides as a miso application using 'slidesApp' and
-- 'defaultEvents'.
runSlides :: [Slide] -> IO ()
runSlides = startApp defaultEvents . slidesApp

-- | Build the miso 'App' for a deck without starting it, so you can customize
-- it before passing it to 'startApp' (for example, to append extra CSS rules):
--
-- @
-- main :: IO ()
-- main = 'startApp' 'defaultEvents' $
--   let app = 'slidesApp' deck
--   in  app { 'styles' = 'styles' app ++ ['Style' myExtraCSS] }
-- @
slidesApp :: [Slide] -> App Model Action
slidesApp slides =
  (component (Model 0 Nothing []) (updateModel (length slides) marks) (viewModel slides))
    { subs   = [ windowSub "keydown" keyDecoder keyAction
               , fullscreenSub
               , windowSub "touchstart" (touchDecoder "touches") TouchStart
               , windowSub "touchend" (touchDecoder "changedTouches") TouchEnd
               ]
    , styles = [ Style slidesCSS, Style pointerCSS ]
    }
  where
    marks = [ (b, i) | (i, s) <- zip [0 ..] slides, b <- slideBookmarks s ]

-- | Listen for Shift+F directly in the DOM @keydown@ callback so that
-- @requestFullscreen()@ runs synchronously inside the user gesture
-- (required by Safari and other strict browsers).
fullscreenSub :: Sub model action
fullscreenSub = createSub acquire release
  where
    acquire = do
      win <- jsg "window"
      cb  <- FFI.addEventListener win "keydown" $ \e -> do
        ctrl <- fromMaybe False <$> (fromJSVal =<< e ! "ctrlKey")
        meta <- fromMaybe False <$> (fromJSVal =<< e ! "metaKey")
        alt  <- fromMaybe False <$> (fromJSVal =<< e ! "altKey")
        k    <- e ! "key"
        len  <- fromMaybe (0 :: Int) <$> (fromJSVal =<< k ! "length")
        ch   <- if len == 1
                  then fromMaybe (0 :: Int) <$> (fromJSVal =<< (k # "charCodeAt" $ [0 :: Int]))
                  else pure 0
        when (not (ctrl || meta || alt) && ch == 70)
          toggleFullscreen
      pure (win, cb)
    release (win, cb) = FFI.removeEventListener win "keydown" cb

-- | Toggle browser fullscreen mode on the document root, with WebKit
-- fallbacks for Safari.
toggleFullscreen :: IO ()
toggleFullscreen = do
  doc  <- jsg "document"
  el   <- doc ! "fullscreenElement"
  wel  <- doc ! "webkitFullscreenElement"
  inFS <- (||) <$> isPresent el <*> isPresent wel
  if inFS
    then exitFS doc
    else FFI.requestFullscreen
  where
    isPresent v = not <$> ((||) <$> isNull v <*> isUndefined v)
    exitFS doc = do
      efs   <- doc ! "exitFullscreen"
      undef <- isUndefined efs
      if undef
        then do
          wefs   <- doc ! "webkitExitFullscreen"
          wundef <- isUndefined wefs
          unless wundef $ void $ doc # "webkitExitFullscreen" $ ()
        else void $ doc # "exitFullscreen" $ ()

-- | The key of a @keydown@ event, ignoring keystrokes with Ctrl, Meta, or Alt.
keyDecoder :: Decoder (Maybe MisoString)
keyDecoder = Decoder
  { decodeAt = DecodeTarget []
  , decoder  = withObject "keydown" $ \o -> do
      ctrl <- o .: "ctrlKey"
      meta <- o .: "metaKey"
      alt  <- o .: "altKey"
      k    <- o .: "key"
      pure (if ctrl || meta || alt then Nothing else Just k)
  }

keyAction :: Maybe MisoString -> Action
keyAction Nothing  = NoOp
keyAction (Just k) = case (fromMisoString k :: String) of
  [c] | isBookmarkKey c -> Bookmark c
  "B"                   -> Back
  "ArrowRight"          -> Next
  "ArrowDown"           -> Next
  " "                   -> Next
  "Enter"               -> Next
  "PageDown"            -> Next
  "ArrowLeft"           -> Prev
  "ArrowUp"             -> Prev
  "Backspace"           -> Prev
  "PageUp"              -> Prev
  "Home"                -> First
  "End"                 -> Last
  _                     -> NoOp
  where
    isBookmarkKey c = ('0' <= c && c <= '9') || ('a' <= c && c <= 'z')

-- | The positions of the touches in a list of them, e.g., @touches@.
touchDecoder :: MisoString -> Decoder [(Double, Double)]
touchDecoder field = Decoder
  { decodeAt = DecodeTarget [field]
  , decoder  = withArray "touches" (mapM touch)
  }
  where
    touch = withObject "touch" $ \o -> (,) <$> o .: "clientX" <*> o .: "clientY"

-- | A swipe, from where a touch started to where it ended: mostly
-- horizontal, and at least 50 pixels long.
swipe :: (Double, Double) -> (Double, Double) -> Maybe Action
swipe (x0, y0) (x1, y1)
  | abs dx >= 50 && abs dx > 2 * abs dy = Just (if dx < 0 then Next else Prev)
  | otherwise                           = Nothing
  where
    dx = x1 - x0
    dy = y1 - y0

-- | Update the model, given the number of slides, and the slide of each
-- bookmark.
updateModel :: Int -> [(Char, Int)] -> Action -> Effect () () Model Action
updateModel n marks = \case
  Next   -> move (+ 1)
  Prev   -> move (subtract 1)
  First  -> move (const 0)
  Last   -> move (const (n - 1))
  GoTo i -> move (const i)
  Bookmark b -> case lookup b marks of
    Just i  -> modify (\m -> if i == slideIndex m then m
                             else m { slideIndex = i, jumpedFrom = slideIndex m : jumpedFrom m })
    Nothing -> pure ()
  Back -> modify (\m -> case jumpedFrom m of
                          i : is -> m { slideIndex = i, jumpedFrom = is }
                          []     -> m)
  Fullscreen -> sync_ toggleFullscreen
  -- Only a one-finger touch can be a swipe; with two it is, e.g., a pinch.
  TouchStart [p] -> modify (\m -> m { swipeFrom = Just p })
  TouchStart _   -> modify (\m -> m { swipeFrom = Nothing })
  TouchEnd ps -> do
    m <- get
    put m { swipeFrom = Nothing }
    case (swipeFrom m, ps) of
      (Just p0, p1 : _) | Just a <- swipe p0 p1 -> updateModel n marks a
      _                                         -> pure ()
  NoOp   -> pure ()
  where
    move :: (Int -> Int) -> Effect () () Model Action
    move f = modify (\m -> m { slideIndex = max 0 (min (n - 1) (f (slideIndex m))) })

viewModel :: [Slide] -> Model -> Html
viewModel slides m =
  H.div_ [P.class_ "deck"]
    [ H.div_ [P.classes_ ["slide", slideLayout s]]
        (slideContent s ++ [H.div_ [P.class_ "slide-number"] [text slideNo]])
    , pointer i
    ]
  where
    s = case drop i slides of
          x : _ -> x
          []    -> Slide "title" ["(no slides)"] []
    i = slideIndex m
    slideNo = ms (i + 1) <> " / " <> ms (length slides)

-----------------------------------------------------------------------------
-- Style

slidesCSS :: MisoString
slidesCSS = mconcat
  [ "html, body { margin: 0; height: 100%; overflow: hidden; background: #222; }"
  , ":fullscreen, ::backdrop { background: #222; }"
  , ".deck { position: fixed; inset: 0; display: flex;"
  , "        align-items: center; justify-content: center; }"
    -- The slide is the largest 16:9 box that fits the window, and all
    -- sizes inside it are relative to its width, so it scales as a unit.
  , ".slide { --w: min(100vw, calc(100vh * 16 / 9));"
  , "         width: var(--w); height: calc(var(--w) * 9 / 16);"
  , "         font-size: calc(var(--w) / 36);"
  , "         box-sizing: border-box; padding: 5% 7%; position: relative;"
  , "         display: flex; flex-direction: column; overflow: hidden;"
  , "         background: #fdfdfb; color: #222;"
  , "         font-family: system-ui, -apple-system, 'Segoe UI', sans-serif; }"
  , ".slide > * { flex-shrink: 0; }"
  , ".slide.title { justify-content: center; align-items: center; text-align: center; }"
  , ".slide h1 { font-size: 2.6em; margin: 0 0 0.3em; }"
  , ".slide h2 { font-size: 1.6em; margin: 0 0 0.5em; padding-bottom: 0.2em;"
  , "            border-bottom: 0.06em solid #b33; }"
  , ".slide .subtitle { font-size: 1.2em; color: #666; margin: 0; }"
  , ".slide .author { font-size: 1.1em; margin: 0.8em 0 0; }"
  , ".slide p { margin: 0.4em 0; }"
  , ".slide ul, .slide ol { margin: 0.4em 0; }"
  , ".slide li { margin: 0.3em 0; }"
  , ".slide li > p { margin: 0; }"
  , ".slide code { font-family: ui-monospace, Menlo, Consolas, monospace; }"
  , ".slide :not(pre) > code { font-size: 0.85em; background: #f0f0eb;"
  , "                          padding: 0.05em 0.25em; border-radius: 0.2em; }"
  , ".slide pre { font-size: 0.75em; background: #f0f0eb; padding: 0.6em 0.9em; margin: 0.6em 0;"
  , "             border-radius: 0.3em; overflow: hidden; }"
  , ".slide img { width: 100%; max-height: 60%; object-fit: contain; }"
  , ".slide img.sized { width: auto; max-height: none; max-width: 100%; }"
  , ".slide.title img.sized { margin-bottom: 1.2em; }"
    -- Diagrams (Miso.Slides.Diagram)
  , ".row { display: flex; align-items: center; justify-content: center; gap: 1.2em;"
  , "       margin: 0.4em 0; }"
  , ".flow { display: flex; align-items: stretch; gap: 0.3em; margin: 0.6em 0; }"
  , ".flow .box { flex: 1 1 0; display: flex; flex-direction: column; justify-content: center;"
  , "             align-items: center; text-align: center; font-size: 0.8em; line-height: 1.2;"
  , "             padding: 0.4em 0.3em; border: 0.07em solid #b33; border-radius: 0.35em;"
  , "             background: #fbeeec; }"
  , ".flow .box small { font-size: 0.75em; color: #666; margin-top: 0.2em; }"
  , ".flow .arrow { align-self: center; color: #b33; }"
  , ".slide.title .flow { width: 80%; margin-top: 1.5em; }"
  , ".fields { display: flex; font-size: 0.7em; }"
  , ".field { box-sizing: border-box; flex: none; text-align: center; padding: 0.2em 0;"
  , "         border: 0.08em solid #555; border-left: none; background: #fff;"
  , "         font-family: ui-monospace, Menlo, Consolas, monospace; white-space: nowrap; }"
  , ".field:first-child { border-left: 0.08em solid #555; }"
  , ".graph { display: flex; justify-content: center; }"
  , ".graph svg { max-width: 100%; height: auto; }"
  , ".slide a { color: #b33; }"
  , ".slide table { border-collapse: collapse; margin: 0.4em 0; }"
  , ".slide th, .slide td { text-align: left; vertical-align: top;"
  , "                       padding: 0.2em 1.2em 0.2em 0; border-bottom: 0.04em solid #ddd; }"
  , ".slide th { color: #b33; font-weight: 600; }"
  , ".slide td:first-child { font-weight: 600; }"
  , ".columns { display: flex; gap: 2em; }"
  , ".column { flex: 1; min-width: 0; }"
  , ".slide-number { position: absolute; right: 1.5em; bottom: 1em;"
  , "                font-size: 0.6em; color: #999; }"
  ]
