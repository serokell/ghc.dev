module Main where

import qualified Text.Blaze.Html5 as H
import Text.Blaze.Html5 ((!))
import qualified Text.Blaze.Html5.Attributes as A
import Text.Blaze.Renderer.Utf8 (renderMarkup)
import qualified Clay as C
import qualified Clay.Media as C.Media
import Clay ((?), (-:))
import qualified Data.ByteString.Lazy as ByteString
import Data.String (IsString(fromString))
import Data.Foldable (traverse_)
import Data.Text (Text)
import qualified Data.Text as T

import Data.Time.Clock
import Data.Time.Calendar

import System.Environment
import System.Directory
import System.FilePath
import System.Exit

main :: IO ()
main = do
  outputDir <- getArgs >>= \case
    [dir] -> return dir
    _ -> die "Usage: ghc-dev-webgen DIR"
  createDirectoryIfMissing True outputDir
  time <- getCurrentTime
  ByteString.writeFile (outputDir </> "index.html") (renderMarkup (mainPage time))

mainPage :: UTCTime -> H.Html
mainPage time = do
  (H.docTypeHtml ! A.lang "en") do
    H.head do
      H.meta ! A.charset "utf-8"
      H.meta
        ! A.name "viewport"
        ! A.content "width=device-width, initial-scale=1.0"
      H.title "GHC Development"
      styleEmbedCss mainStyle
    H.body do
      (H.div ! A.class_ "header") do
        headerHtml
      (H.div ! A.class_ "topics") do
        traverse_ topicHtml topics
      (H.div ! A.class_ "footer") do
        footerHtml time

headerHtml :: H.Html
headerHtml = do
  H.h1 "The Glasgow Haskell Compiler"
  H.h2 "a contributor's cheatsheet"

footerHtml :: UTCTime -> H.Html
footerHtml time = do
  H.p do
    H.a "Serokell" ! A.href "https://serokell.io/"
    ", " <> fromString (showGregorian (utctDay time))
    ". "
    H.a "Source on GitHub"  ! A.href "https://github.com/serokell/ghc.dev/"

mainStyle :: C.Css
mainStyle = do
  C.body <> C.html ? do
    C.sym C.margin C.nil
    C.sym C.padding C.nil
    "font-family" -: "system-ui,-apple-system,BlinkMacSystemFont,\"Segoe UI\",Roboto,Oxygen-Sans,Ubuntu,Cantarell,\"Helvetica Neue\",sans-serif"
  C.body ? do
    C.backgroundColor "#222222"
    C.color "#BDBDC4"
    C.minHeight (C.vh 100)
    C.display C.flex
    C.flexDirection C.column
  C.a ? do
    C.color "#E7E7ED"
    "text-decoration-color" -: "#6A6A72"
    "text-underline-offset" -: "0.15em"
  "a:hover" ? ("text-decoration-color" -: "#E7E7ED")
  -- Browsers shrink text set in monospace alone; naming the family twice
  -- turns that off, and the size is set relative to the text instead.
  C.code ? do
    "font-family" -: "monospace, monospace"
    C.fontSize (C.em 0.8125)
    C.backgroundColor (C.rgba 0 0 0 0.2)
    C.padding (C.em 0.15) (C.em 0.3) (C.em 0.15) (C.em 0.3)
    C.borderRadius (C.px 3) (C.px 3) (C.px 3) (C.px 3)
  "a code" ? C.backgroundColor C.transparent
  ".nowrap" ? C.whiteSpace C.nowrap
  snippetCss
  ".header" ? do
    C.color "#E7E7ED"
    C.padding (C.px 72) (C.px 24) (C.px 60) (C.px 24)
    -- Two soft colour fields light the band from opposite corners, and a layer
    -- of grain over them makes it read as a surface (and hides any banding).
    C.backgroundColor "#2B2155"
    "background-image" -: T.intercalate ", "
      [ headerGrain,
        "radial-gradient(55% 140% at 12% 0%, #4B2F8F, transparent)",
        "radial-gradient(50% 130% at 90% 100%, #1D3F72, transparent)" ]
    "background-blend-mode" -: "soft-light, normal, normal"
    C.textAlign C.center
    C.h1 ? do
      "font-size" -: "clamp(30px, 5vw, 44px)"
      C.margin C.nil C.nil (C.px 10) C.nil
      C.fontWeight (C.weight 700)
      C.letterSpacing (C.em (-0.01))
      "text-wrap" -: "balance"
    C.h2 ? do
      C.fontSize (C.px 13)
      C.fontWeight (C.weight 400)
      C.letterSpacing (C.em 0.08)
      C.textTransform C.uppercase
      C.color "#97979E"
      C.sym C.margin C.nil
  ".topics" ? do
    "flex" -: "1"
    C.padding (C.px 40) (C.px 30) (C.px 40) (C.px 30)
    C.display C.grid
    C.justifyContent C.center
    "grid-template-columns" -: "repeat(auto-fill, minmax(min(320px, 100%), 360px))"
    "grid-gap" -: "24px"
    "grid-auto-rows" -: "min-content"
  C.query C.all [C.Media.minWidth (C.px 1600)] $ do
    ".topics" ? do
      "grid-template-columns" -: "repeat(4, 360px)"
  ".topic" ? do
    C.padding (C.px 22) (C.px 20) (C.px 8) (C.px 20)
    C.border (C.px 1) C.solid (C.rgb 0x33 0x33 0x33)
    C.borderRadius (C.px 6) (C.px 6) (C.px 6) (C.px 6)
    C.backgroundColor (C.rgba 255 255 255 0.025)
    "overflow-wrap" -: "break-word"
    C.transition "border-color" (C.ms 150) C.ease (C.sec 0)
    C.h2 ? do
      C.fontSize (C.px 20)
      C.fontWeight (C.weight 600)
      C.color "#E7E7ED"
      C.margin C.nil C.nil (C.px 14) C.nil
      C.paddingBottom (C.px 12)
      C.borderBottom (C.px 1) C.solid (C.rgb 0x33 0x33 0x33)
    C.p ? do
      C.fontSize (C.px 15)
      C.lineHeight (C.unitless 1.6)
      C.margin C.nil C.nil (C.px 14) C.nil
      "text-wrap" -: "pretty"
  ".topic:hover" ? C.borderColor "#56565F"
  traverse_ topicCss topics
  ".footer" ? do
    C.margin C.nil C.auto C.nil C.auto
    C.padding (C.px 24) (C.px 24) (C.px 16) (C.px 24)
    C.fontSize (C.px 13.5)
    C.color "#97979E"
    C.textAlign C.center
    C.a ? C.color C.inherit
  C.query C.all [C.Media.maxWidth (C.px 640)] $ do
    ".header" ? C.padding (C.px 48) (C.px 20) (C.px 40) (C.px 20)
    ".topics" ? do
      C.padding (C.px 20) (C.px 12) (C.px 20) (C.px 12)
      "grid-gap" -: "16px"

-- The horizontal extent of the pipeline drawing, with a little margin.
pipelineLeft, pipelineWidth :: Int
pipelineLeft = 2
pipelineWidth = 346

-- The stages of the pipeline: where each is drawn, its name, and the flags
-- that dump it.
pipelineStages :: [(Int, H.Html, [String])]
pipelineStages =
  [ (24, "Haskell", []),
    (84, "HsSyn", ["-ddump-parsed-ast", "-ddump-rn-ast", "-ddump-tc-ast"]),
    (150, "Core", ["-ddump-ds", "-ddump-simpl"]),
    (216, "STG", ["-ddump-stg-final"]),
    (273, "Cmm", ["-ddump-cmm"]),
    (330, "asm", ["-ddump-asm", "-ddump-llvm"]) ]

-- A line drawing of the compiler pipeline. A wire runs through the stages: a
-- source file; its syntax tree; Core, a lambda circled by the simplifier's
-- iterations; an STG closure, an info pointer followed by its payload; a Cmm
-- control-flow graph; and finally the machine code, a chip that the wire plugs
-- into.
--
-- A signal follows the cursor across the card (see 'pipelineScript'): a short
-- glowing dash runs along the wire, goes round the simplifier's loop twice,
-- and ends in the chip. At Cmm it splits in two, one for each branch, and the
-- two meet again on the other side. The dash follows a path of its own, but
-- it is masked by the drawing, so it lights up only the strokes it passes
-- over: it vanishes inside a stage and jumps the gap in the loop.
pipelineDiagram :: Text
pipelineDiagram = T.concat
  [ "<svg class='pipeline' viewBox='", viewBox, "' aria-hidden='true'><defs><style>",
    -- The dash is a dim tail with a bright head. The gap after it is longer
    -- than the path, so there is only ever one dash; at rest it is out of
    -- sight, past the end of the path. The colours are opaque, so that where
    -- the two signals overlap, they are no brighter than one.
    ".pipeline-signal path{fill:none;stroke-width:3;stroke-linecap:round;",
    "stroke-dashoffset:-1000}",
    ".pipeline-signal .t{stroke:#ABA3CF;stroke-dasharray:", showT signalTail, " 2000}",
    ".pipeline-signal .h{stroke:#CFC4FF;stroke-dasharray:", showT signalHead, " 2000}",
    "@media (prefers-reduced-motion:reduce){.pipeline-signal{display:none}}",
    "</style>",
    "<mask id='pipeline-strokes' maskUnits='userSpaceOnUse' ", region, ">",
    "<g fill='none' stroke='#fff' stroke-width='2.25' stroke-linecap='round' ",
    "stroke-linejoin='round'>", pipeline, "</g></mask>",
    "<filter id='pipeline-glow' filterUnits='userSpaceOnUse' ", region, ">",
    "<feGaussianBlur stdDeviation='1.5' result='b'/>",
    "<feMerge><feMergeNode in='b'/><feMergeNode in='SourceGraphic'/></feMerge>",
    "</filter></defs>",
    "<g fill='none' stroke='#97979E' stroke-width='1.25' stroke-linecap='round' ",
    "stroke-linejoin='round'>", pipeline, "</g>",
    "<g class='pipeline-signal' filter='url(#pipeline-glow)'><g mask='url(#pipeline-strokes)'>",
    -- The tails first, so that neither signal's tail covers the other's head.
    signal "t" Upper, signal "t" Lower, signal "h" Upper, signal "h" Lower,
    "</g></g></svg>" ]
  where
    viewBox = T.unwords (map showT [pipelineLeft, -17, pipelineWidth, 34])
    region = "x='" <> showT pipelineLeft <> "' y='-17' width='" <> showT pipelineWidth <> "' height='34'"
    signal :: Text -> Branch -> Text
    signal part branch =
      "<path class='" <> part <> "' d='" <> route branch <> "'/>"
    route branch = T.concat
      [ -- Along the wire into the loop, entering it on the left.
        "M", showT signalStart, " 0H", showT loopLeft,
        -- Clockwise, as the arrow points, twice round and out on the right.
        T.concat (replicate 2 (halfTurn loopRight <> halfTurn loopLeft)),
        halfTurn loopRight,
        -- On to Cmm, through the upper block or the lower one.
        "H257h3",
        case branch of
          Upper -> "q3 0 3-3v-3q0-3 3-3h2H278h2q3 0 3 3v3q0 3 3 3h3"
          Lower -> "q3 0 3 3v3q0 3 3 3h2H278h2q3 0 3-3v-3q0-3 3-3h3",
        -- And into the chip.
        "H", showT signalEnd ]
    halfTurn x = "A15 15 0 0 1 " <> showT x <> " 0"

data Branch = Upper | Lower

-- Where the signal starts and ends; where it enters and leaves the loop; and
-- the lengths of its tail and head.
signalStart, signalEnd, loopLeft, loopRight, signalTail, signalHead :: Int
signalStart = 30
signalEnd = 330
loopLeft = 135
loopRight = 165
signalTail = 21
signalHead = 5

-- Move the signal with the cursor: wherever the cursor is across the card,
-- the head of the dash is right below it. The loop is narrow, but the signal
-- goes round it twice and a half, so it spins fast as the cursor passes over
-- Core. Past either end of the path, the dash is out of sight.
pipelineScript :: Text
pipelineScript = T.concat
  [ "(() => {",
    "const card = document.querySelector('.topic-pipeline');",
    "const svg = card.querySelector('.pipeline');",
    "const tails = svg.querySelectorAll('.pipeline-signal .t');",
    "const heads = svg.querySelectorAll('.pipeline-signal .h');",
    "const route = heads[0];",
    "const total = route.getTotalLength();",
    "const loopIn = ", showT (loopLeft - signalStart), ";",
    "const loopOut = loopIn + 2.5 * Math.PI * ", showT (loopRight - loopLeft), ";",
    -- How far along the path the signal is when the cursor is at x.
    "function along(x) {",
    "  if (x <= ", showT loopLeft, ") return x - ", showT signalStart, ";",
    "  if (x < ", showT loopRight, ") return loopIn + (x - ", showT loopLeft, ") / ",
         showT (loopRight - loopLeft), " * (loopOut - loopIn);",
    "  if (x >= ", showT signalEnd, ") return total + x - ", showT signalEnd, ";",
    -- Past the loop, the path never turns back, so search for x on it.
    "  let lo = loopOut, hi = total;",
    "  for (let i = 0; i < 16; i++) {",
    "    const mid = (lo + hi) / 2;",
    "    if (route.getPointAtLength(mid).x < x) lo = mid; else hi = mid;",
    "  }",
    "  return hi;",
    "}",
    "function show(l) {",
    "  for (const t of tails) t.style.strokeDashoffset = ", showT signalTail, " - l;",
    "  for (const h of heads) h.style.strokeDashoffset = ", showT signalHead, " - l;",
    "}",
    "card.addEventListener('pointermove', e => {",
    "  const p = new DOMPoint(e.clientX, e.clientY).matrixTransform(svg.getScreenCTM().inverse());",
    "  show(along(p.x));",
    "});",
    "card.addEventListener('pointerleave', () => show(-1000));",
    "})();" ]

pipeline :: Text
pipeline = T.concat
  [ -- The wire between the stages.
    "<path d='M34 0h37M97 0h38M165 0h37M230 0h27M289 0h31'/>",
    -- Source file.
    "<path d='M14-13h14l6 6v20h-20zM28-13v6h6M19-2h10M19 3h10M19 8h6'/>",
    -- Syntax tree.
    "<path d='M84-7v12M84-7c0 6-10 6-10 12M84-7c0 6 10 6 10 12'/>",
    "<circle cx='84' cy='-10' r='3'/><circle cx='74' cy='8' r='3'/>",
    "<circle cx='84' cy='8' r='3'/><circle cx='94' cy='8' r='3'/>",
    -- Core, and the simplifier going round. The lambda is placed by eye
    -- rather than by its bounding box, which would put it too far left.
    "<path d='M146.7-6.5l8 13M150.7 0l-4 6.5'/>",
    "<path d='M157.5-13A15 15 0 1 1 142.5-13M140.5-8.4l2-4.6-5-0.6'/>",
    -- STG closure.
    "<path d='M202-7h28v14h-28zM211-7v14M221-7v14'/><circle cx='206.5' cy='0' r='1.5'/>",
    -- Cmm control-flow graph: the wire branches into two basic blocks
    -- and joins again. The branches are routed like traces on a board,
    -- and together they read as a pair of curly braces, as in Cmm syntax.
    "<path d='M268-11.5h10v5h-10zM268 6.5h10v5h-10z'/>",
    "<path d='M257 0h3q3 0 3-3v-3q0-3 3-3h2M278-9h2q3 0 3 3v3q0 3 3 3h3",
    "M257 0h3q3 0 3 3v3q0 3 3 3h2M278 9h2q3 0 3-3v-3q0-3 3-3h3'/>",
    -- Machine code, running on a chip.
    "<path d='M320-10h20v20h-20zM326-4h8v8h-8z'/>",
    "<path d='M316-5h4M316 5h4M340-5h4M340 0h4M340 5h4",
    "M325-14v4M330-14v4M335-14v4M325 10v4M330 10v4M335 10v4'/>" ]

showT :: Show a => a -> Text
showT = T.pack . show

-- Film grain: monochrome fractal noise, blended over the header background.
headerGrain :: Text
headerGrain = svgUrl $ T.concat
  [ "<svg xmlns='http://www.w3.org/2000/svg' width='220' height='220'>",
    "<filter id='n'><feTurbulence type='fractalNoise' baseFrequency='0.9' ",
    "numOctaves='3' stitchTiles='stitch'/><feColorMatrix type='saturate' values='0'/>",
    "</filter><rect width='100%' height='100%' filter='url(#n)' opacity='0.55'/></svg>" ]

svgUrl :: Text -> Text
svgUrl svg = "url(\"data:image/svg+xml," <> urlEncode svg <> "\")"
  where
    urlEncode =
      T.replace "<" "%3C" . T.replace ">" "%3E" . T.replace "#" "%23" . T.replace "%" "%25"

snippetCss :: C.Css
snippetCss = do
  ".snippet" ? do
    C.display C.block
    C.fontSize (C.em 0.8125)
    C.lineHeight (C.unitless 1.5)
    C.backgroundColor (C.rgba 0 0 0 0.25)
    C.color "#E7E7ED"
    C.padding (C.px 12) (C.px 14) (C.px 12) (C.px 14)
    C.borderRadius (C.px 4) (C.px 4) (C.px 4) (C.px 4)
    C.margin C.nil C.nil (C.px 14) C.nil
  ".prompt::before" ? C.color "#707078"
  ".prompt" ? do
    let m = 2
    C.marginLeft (C.em m)
    C.textIndent (C.indent (C.em (negate m)))
  ".prompt::before" ? C.content (C.stringContent "$ ")

topicHtml :: Topic -> H.Html
topicHtml Topic{topicName, topicTitle, topicContent} = do
  let topicClasses = fromString ("topic topic-" <> topicName)
  (H.div ! A.class_ topicClasses) do
    H.h2 topicTitle
    topicContent

topicCss :: Topic -> C.Css
topicCss Topic{topicName, topicStyle} =
  fromString (".topic-" <> topicName) ? topicStyle

styleEmbedCss :: C.Css -> H.Html
styleEmbedCss = H.style . H.preEscapedToHtml . C.renderWith C.compact []

ndash :: H.Html
ndash = "–"

commaList :: [H.Html] -> H.Html -> H.Html
commaList [] z = z
commaList (x:xs) z = x <> ", " <> commaList xs z

data Ref =
  RefGitMaster |
  RefUsersGuide |
  RefLibrariesHaddock |
  RefGHC_Wiki |
  RefGitLab |
  RefGitLabMergeRequest |
  RefReportBug |
  RefGhcProposals |
  RefGhcDevsMailingList |
  RefNix |
  RefGHC_Nix

ref :: IsString s => Ref -> s
ref = \case
  RefGitMaster -> "https://gitlab.haskell.org/ghc/ghc/commits/master"
  RefUsersGuide -> "https://ghc.gitlab.haskell.org/ghc/doc/users_guide/"
  RefLibrariesHaddock -> "https://ghc.gitlab.haskell.org/ghc/doc/libraries/"
  RefGHC_Wiki -> "https://gitlab.haskell.org/ghc/ghc/wikis/home"
  RefGitLab -> "https://gitlab.haskell.org/ghc/ghc"
  RefGitLabMergeRequest -> "https://gitlab.haskell.org/ghc/ghc/wikis/Contributing-a-Patch#opening-a-merge-request"
  RefReportBug -> "https://gitlab.haskell.org/ghc/ghc/issues"
  RefGhcProposals -> "https://github.com/ghc-proposals/ghc-proposals"
  RefGhcDevsMailingList -> "https://mailman.haskell.org/archives/list/ghc-devs@haskell.org/"
  RefNix -> "https://nixos.org/nix/"
  RefGHC_Nix -> "https://gitlab.haskell.org/ghc/ghc.nix"

data Topic =
  Topic
    { topicName :: String,
      topicTitle :: H.Html,
      topicContent :: H.Html,
      topicStyle :: C.Css }

topics :: [Topic]
topics =
  [ topicDocs,
    topicCode,
    topicSystem,
    topicBuild,
    topicRunning,
    topicTesting,
    topicPipeline,
    topicDebugging,
    topicBuildingDocs,
    topicCommunication ]

topicDocs :: Topic
topicDocs =
  Topic
    { topicName = "docs",
      topicTitle = "Documentation",
      topicContent,
      topicStyle }
  where
    topicContent = do
      H.p do
        "The "
        H.a "Wiki" ! A.href (ref RefGHC_Wiki)
        " is a comprehensive resource about GHC development."
        " Use it when this cheatsheet is insufficient."
      H.p do
        "Documentation for "
        H.a "master" ! A.href (ref RefGitMaster)
        " is built with GitLab CI:"
      H.p do
        H.a "User's Guide" ! A.href (ref RefUsersGuide)
        " " <> ndash <> " "
        commaList ["command line options", "language extensions"] "and so on"
        "."
      H.p do
        H.a "Libraries" ! A.href (ref RefLibrariesHaddock)
        " " <> ndash <> " Haddock for "
        commaList
          (map H.code ["base", "containers", "transformers"])
          "and other boot libraries"
        "."
    topicStyle = do pure ()

prompt :: [H.Html] -> H.Html
prompt parts = (H.div ! A.class_ "prompt") (go parts)
  where
    go [] = mempty
    go [x] = x
    go (x:xs) = x <> " " <> go xs

nowrap :: (H.Html -> H.Html) -> H.Html -> H.Html
nowrap = (! A.class_ "nowrap")

snippet :: H.Html -> H.Html
snippet = H.code ! A.class_ "snippet"

topicCode :: Topic
topicCode =
  Topic
    { topicName = "code",
      topicTitle = "Getting the Code",
      topicContent,
      topicStyle }
  where
    topicContent = do
      H.p do
        "GHC has its own "
        H.a "GitLab instance" ! A.href (ref RefGitLab)
        "."
      snippet do
        prompt
          [ "git", "clone", nowrap H.span "--recurse-submodules",
            "https://gitlab.haskell.org/" <> H.wbr <> "ghc/ghc.git" ]
      H.p do
        nowrap H.code "git pull"
        " also requires "
        nowrap H.code "--recurse-submodules"
        " because GHC uses git submodules."
    topicStyle = do pure()

topicSystem :: Topic
topicSystem =
  Topic
    { topicName = "system",
      topicTitle = "Preparing the System",
      topicContent,
      topicStyle }
  where
    topicContent = do
      H.p do
        H.a "Nix" ! A.href (ref RefNix)
        " users are fortunate to have "
        H.a (H.code "ghc.nix") ! A.href (ref RefGHC_Nix)
        ":"
      snippet do
        prompt [ "nix", "develop", "git+" <> H.wbr <> "https://gitlab.haskell.org/" <> H.wbr <> "ghc/ghc.nix.git", "-c", "$SHELL" ]
      H.p do
        "This will install "
        H.code "alex" <> ", "
        H.code "happy" <> ", "
        H.code "texlive" <> ", "
        "and other build dependencies."
    topicStyle = do pure()

topicBuild :: Topic
topicBuild =
  Topic
    { topicName = "build",
      topicTitle = "Building the Compiler",
      topicContent,
      topicStyle }
  where
    topicContent = do
      H.p "For the first time:"
      snippet do
        prompt ["./boot && ./configure"]
      H.p ("or, if you use " <> H.code "ghc.nix" <> ":")
      snippet do
        prompt ["./boot && configure_ghc"]
      H.p "Then:"
      snippet do
        prompt ["cabal", "v2-update"]
        prompt
          [ "hadrian/build", "-j" ]
      H.p ("Quick " <> H.code "stage2" <> " rebuild:")
      snippet do
        prompt
          [ "hadrian/build", "-j",
            nowrap H.span "--freeze1" ]
    topicStyle = do pure()

topicRunning :: Topic
topicRunning =
  Topic
    { topicName = "running",
      topicTitle = "Running",
      topicContent,
      topicStyle }
  where
    topicContent = do
      H.p do
        "The build artifacts are stored in the "
        H.code "_build"
        " directory."
      H.p "Run the freshly built GHCi:"
      snippet do
        prompt [ nowrap H.span "_build/stage1/bin/ghc",
                 nowrap H.span "--interactive"]
    topicStyle = do pure()

topicPipeline :: Topic
topicPipeline =
  Topic
    { topicName = "pipeline",
      topicTitle = "The Pipeline",
      topicContent,
      topicStyle }
  where
    topicContent = do
      (H.div ! A.class_ "pipeline-figure") do
        H.preEscapedToHtml pipelineDiagram
        H.script (H.preEscapedToHtml pipelineScript)
        (H.div ! A.class_ "pipeline-labels") $
          traverse_ label pipelineStages
      H.p "Dump the output of each stage:"
      snippet $
        sequence_
          [ prompt [nowrap H.span "_build/stage1/bin/ghc", nowrap H.span (H.toHtml flag)]
          | (_, _, flags) <- pipelineStages, flag <- flags ]
    -- The labels are HTML rather than SVG text, so that they stay the same
    -- size however wide the drawing is; each is centred under its stage.
    label :: (Int, H.Html, [String]) -> H.Html
    label (x, name, _) =
      H.span name ! A.style (fromString ("left:" <> show (percent x) <> "%"))
    percent :: Int -> Double
    percent x = fromIntegral (round (1000 * fromIntegral (x - pipelineLeft) / fromIntegral pipelineWidth :: Double) :: Int) / 10
    topicStyle = do
      -- The commands do not wrap. Each line reaches into the right padding of
      -- the snippet, and a command too long for the card fades out there and
      -- is clipped; the hidden part is still there to be selected and copied.
      ".prompt" ? do
        C.whiteSpace C.nowrap
        C.overflow C.hidden
        -- No hanging indent, which would be clipped and is not needed
        -- when nothing wraps.
        C.marginLeft C.nil
        C.textIndent (C.indent C.nil)
        C.marginRight (C.px (-14))
        C.paddingRight (C.px 14)
        let fade = "linear-gradient(90deg, #000 calc(100% - 14px), transparent)"
        "-webkit-mask-image" -: fade
        "mask-image" -: fade
      ".pipeline-figure" ? do
        C.maxWidth (C.px 600)
        C.margin (C.px 10) C.auto (C.px 24) C.auto
      ".pipeline" ? do
        C.display C.block
        C.width (C.pct 100)
        C.height C.auto
      ".pipeline-labels" ? do
        C.position C.relative
        C.height (C.px 16)
        C.marginTop (C.px 8)
        C.fontSize (C.px 12)
        C.color "#97979E"
        "-webkit-user-select" -: "none"
        "user-select" -: "none"
        C.span ? do
          C.position C.absolute
          "transform" -: "translateX(-50%)"
          C.whiteSpace C.nowrap

topicBuildingDocs :: Topic
topicBuildingDocs =
  Topic
    { topicName = "build-docs",
      topicTitle = "Building the User's Guide",
      topicContent,
      topicStyle
    }
  where
    topicContent = do
      H.p "To build the User's Guide and Haddock documentation for boot libraries:"
      snippet do
        prompt
          [ "hadrian/build", "-j",
            nowrap H.span "--freeze1",
            nowrap H.span "docs --docs=no-sphinx-pdfs" ]
      H.p "The generated HTML documentation is saved at:"
      snippet "_build/docs/html/index.html"
    topicStyle = do pure ()

topicTesting :: Topic
topicTesting =
  Topic
    { topicName = "testing",
      topicTitle = "Testing",
      topicContent,
      topicStyle }
  where
    topicContent = do
      H.p "Run a particular set of tests:"
      snippet do
        prompt
          [ "hadrian/build", "-j",
            nowrap H.span "--freeze1",
            "test",
            nowrap H.span "--only=\"T1 T2 T3\"" ]
      H.p do
        "Use "
        H.code "-a"
        " to accept the output of failing tests."
      H.p do
        "Omit "
        H.code "--only"
        " to run the entire testsuite."
    topicStyle = do pure()

topicDebugging :: Topic
topicDebugging =
  Topic
    { topicName = "debugging",
      topicTitle = "Debugging",
      topicContent,
      topicStyle }
  where
    topicContent = do
      H.p do
        "Pass the "
        nowrap H.code "-ddump-tc-trace"
        " flag to dump the type checker debug output; "
        nowrap H.code "-ddump-rn-trace"
        " for the renamer."
      H.p "Build GHC with assertions enabled:"
      snippet do
        prompt
          [ "hadrian/build", "-j",
            nowrap H.span "--flavour=Devel2" ]
      H.p "Note that some tests may not pass in this configuration."
    topicStyle = do pure()

topicCommunication :: Topic
topicCommunication =
  Topic
    { topicName = "communication",
      topicTitle = "Communication",
      topicContent,
      topicStyle }
  where
    topicContent = do
      H.p do
        "To report a bug, use the "
        H.a "GitLab issue tracker" ! A.href (ref RefReportBug)
        "."
      H.p do
        "To contribute a change, open a "
        H.a "GitLab merge request" ! A.href (ref RefGitLabMergeRequest)
        "."
      H.p do
        "To propose a new language feature, the "
        H.a (nowrap H.code "ghc-proposals") ! A.href (ref RefGhcProposals)
        " platform."
      H.p do
        "For a technical discussion or a question, the "
        H.a (nowrap H.code "ghc-devs") ! A.href (ref RefGhcDevsMailingList)
        " mailing list or the "
        H.code "#ghc" <> " channel on libera.chat (IRC)."
    topicStyle = do pure()
