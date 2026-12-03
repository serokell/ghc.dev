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
    C.backgroundColor "#2B2155"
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
