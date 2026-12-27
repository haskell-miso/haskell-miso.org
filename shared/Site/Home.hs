-----------------------------------------------------------------------------
-- | The landing page.
--
-- The page shows miso rather than describing it: the hero is a running
-- program next to its source, with the model, update, view loop traced
-- under it as you click; one component is drawn on three screens; the
-- examples are played in place. Each section is headed by its own type
-- signature, and the interactive ones open to the code that runs them.
--
-- The code between @-- >>> name@ and @-- <<< name@ is shown on the page as
-- @nameSource@; @bun scripts/check-demos.ts@ checks that the two are the
-- same, as it does for "Site.Demos".
module Site.Home
  ( homePage
  ) where
-----------------------------------------------------------------------------
import           Miso
import           Miso.JSON (FromJSON (..), withObject, (.:))
import           Miso.Navigator (copyClipboard)
import           Control.Concurrent (threadDelay)
import           Data.Maybe (isJust, isNothing)
import qualified Miso.CSS as CSS
import qualified Miso.Html.Element as H
import qualified Miso.Html.Event as E
import qualified Miso.Html.Property as P
import           Miso.Lens
import           Miso.String (MisoString, ms)
import qualified Miso.String as MS
-----------------------------------------------------------------------------
import           Site.Bowl
import           Site.Examples (Example (..), catalogue)
import           Site.I18n
import           Site.Icons
import           Site.Logo
import           Site.Prose (Nav (..), navigate)
import           Site.Route
import           Site.Styles (logoTilt, easeOut)
import           Site.Syntax (haskell)
import           Site.Types
-----------------------------------------------------------------------------
homePage :: Component Ctx () () Nav
homePage = (component () navigate view) { useContext = True }
  where
    view () = vcontext $ \ctx ->
      H.div_ [ P.class_ "home" ]
        [ hero ctx
        , targets ctx
        , pillars ctx
        , features ctx
        , arcadeSection ctx
        , timeline ctx
        , aiSection ctx
        ]
-----------------------------------------------------------------------------
-- | The head of a section: its type signature, a title, a line of prose
-- and, when the section has source to show, a drawer with that source.
sectionHead
  :: Ctx
  -> MisoString
  -- ^ the type signature of the section
  -> Maybe MisoString
  -- ^ the source the drawer opens to
  -> [View Ctx props model action]
  -- ^ title
  -> [View Ctx props model action]
  -- ^ subtitle
  -> View Ctx props model action
sectionHead ctx sig source title subtitle =
  vfrag
    [ H.div_ [ P.class_ "section-head" ]
        [ H.p_ [ P.class_ "sig" ] [ H.code_ [] [ text sig ] ]
        , H.h2_ [] title
        , H.p_ [] subtitle
        ]
    , case source of
        Nothing  -> vfrag []
        Just src ->
          H.details_ [ P.class_ "source" ]
            [ H.summary_ []
                [ H.span_ [ P.class_ "source-lambda", P.aria_ "hidden" "true" ] [ "λ" ]
                , t ctx SourceToggle
                ]
            , haskell src
            ]
    ]
-----------------------------------------------------------------------------
-- Hero: the pitch on one side, a running program on the other -------------
-----------------------------------------------------------------------------
hero :: Ctx -> View Ctx () () Nav
hero ctx =
  H.section_ [ P.class_ "hero" ]
    [ H.div_ [ P.class_ "hero-bg", P.aria_ "hidden" "true" ]
        [ H.div_ [ P.class_ "hero-grid" ] []
        , H.div_ [ P.class_ "hero-sparks" ]
            [ H.span_ [ P.classes_ [ "spark", "spark-h", "spark-" <> ms i ] ] [] | i <- [1 .. 4 :: Int] ]
        , H.div_ [ P.class_ "hero-sparks" ]
            [ H.span_ [ P.classes_ [ "spark", "spark-v", "spark-" <> ms i ] ] [] | i <- [5 .. 8 :: Int] ]
        , H.div_ [ P.classes_ [ "hero-blob", "hero-blob-a" ] ] []
        , H.div_ [ P.classes_ [ "hero-blob", "hero-blob-b" ] ] []
        ]
    , H.div_ [ P.class_ "hero-inner" ]
        [ H.div_ [ P.class_ "hero-text" ]
            [ "hero-logo" +> heroLogo
            , H.p_ [ P.class_ "hero-eyebrow" ] [ t ctx HeroEyebrow ]
            , "hero-stars" +> heroStars
            , H.h1_ [ P.class_ "hero-title" ] [ t ctx HeroTitle ]
            , H.p_ [ P.class_ "hero-subtitle" ] [ t ctx HeroSubtitle ]
            , H.div_ [ P.class_ "hero-actions" ]
                [ H.a_
                    [ P.classes_ [ "btn", "btn-primary" ]
                    , P.href_ (routeHref Docs)
                    , E.onClickPrevent (Go Docs)
                    ]
                    [ t ctx HeroGetStarted, H.span_ [ P.class_ "btn-arrow" ] [ "→" ] ]
                , H.a_
                    [ P.classes_ [ "btn", "btn-ghost" ]
                    , P.href_ "https://github.com/dmjio/miso"
                    , P.target_ "_blank", P.rel_ "noopener"
                    ]
                    [ iconGitHub, t ctx HeroGitHub ]
                ]
            , "hero-terminal" +> heroTerminal
            ]
        , program ctx
        ]
    ]
-----------------------------------------------------------------------------
-- | The program of the hero: the source of a counter, the counter itself,
-- and under it the loop that every click goes round.
program :: Ctx -> View Ctx () () Nav
program ctx =
  H.div_ [ P.class_ "hero-program" ]
    [ H.div_ [ P.class_ "program" ]
        [ H.div_ [ P.class_ "code-pane" ]
            [ H.div_ [ P.class_ "code-pane-bar" ]
                [ H.span_ [ P.class_ "dot" ] [], H.span_ [ P.class_ "dot" ] [], H.span_ [ P.class_ "dot" ] []
                , H.span_ [ P.class_ "code-pane-title" ] [ "Main.hs" ]
                ]
            , haskell counterSource
            ]
        , H.div_ [ P.class_ "program-run" ]
            [ H.span_ [ P.class_ "demo-badge" ] [ H.span_ [ P.class_ "demo-dot" ] [], t ctx CodeLive ]
            , "counter-demo" +> counterDemo
            ]
        ]
    , H.p_ [ P.class_ "program-note" ]
        [ t ctx HeroProgramNote, " "
        , H.a_ [ P.href_ "https://try.haskell-miso.org", P.target_ "_blank", P.rel_ "noopener" ]
            [ t ctx HeroPlayground, H.span_ [ P.class_ "btn-arrow" ] [ "→" ] ]
        ]
    ]
-----------------------------------------------------------------------------
counterSource :: MisoString
counterSource = """
  import Miso
    ( Component, Effect, View, component
    , vfrag, text, startApp, defaultEvents
    )
  import Miso.Lens (this, (+=), (-=), (.=))
  import Miso.String (ms)
  import Miso.Html.Element (button_)
  import Miso.Html.Event (onClick)

  data Action = Add | Subtract | Reset

  counter
    :: Component context props Int Action
  counter = component m u v
    where
      m :: Int
      m = 0

      u :: Action
        -> Effect context props Int Action
      u = \\case
        Add      -> this += 1
        Subtract -> this -= 1
        Reset    -> this .= 0

      v :: Int
        -> View context props Int Action
      v n = vfrag
        [ button_ [ onClick Subtract ] [ "−" ]
        , text (ms n)
        , button_ [ onClick Add ] [ "+" ]
        , button_ [ onClick Reset ] [ "reset" ]
        ]

  main :: IO ()
  main = startApp defaultEvents counter
  """
-----------------------------------------------------------------------------
data CounterAction = Add | Subtract | Reset
  deriving (Show, Eq)
-----------------------------------------------------------------------------
-- | The counter, with what the last trip round the loop did: the action
-- and the count before it. The tick restarts the trace's animation.
data Loop
  = Loop
  { _loopCount :: Int
  , _loopLast  :: Maybe (CounterAction, Int)
  , _loopTick  :: Int
  } deriving (Show, Eq)
-----------------------------------------------------------------------------
counterDemo :: Component Ctx () Loop CounterAction
counterDemo = (component (Loop 0 Nothing 0) update view) { useContext = True }
  where
    update action = this %= turn action

    turn :: CounterAction -> Loop -> Loop
    turn action (Loop n _ tick) = Loop (run action n) (Just (action, n)) (tick + 1)

    run :: CounterAction -> Int -> Int
    run = \case
      Add      -> (+ 1)
      Subtract -> subtract 1
      Reset    -> const 0

    -- what the update of the source above runs for an action
    clause :: CounterAction -> MisoString
    clause = \case
      Add      -> "this += 1"
      Subtract -> "this -= 1"
      Reset    -> "this .= 0"

    view (Loop n prev tick) = vcontext $ \ctx ->
      H.div_ [ P.class_ "loop-demo" ]
        [ H.div_ [ P.class_ "counter" ]
            [ H.button_ [ P.class_ "counter-btn", P.type_ "button", E.onClick Subtract, P.aria_ "label" "decrement" ] [ "−" ]
            , H.span_ [ P.class_ "counter-value" ] [ text (ms n) ]
            , H.button_ [ P.class_ "counter-btn", P.type_ "button", E.onClick Add, P.aria_ "label" "increment" ] [ "+" ]
            , H.button_ [ P.class_ "counter-reset", P.type_ "button", E.onClick Reset ] [ "reset" ]
            ]
          -- keyed on the tick: every action mounts a new list, which plays
          -- the stages' animation from the start
        , H.ol_
            [ P.classList_ [ ("loop", True), ("idle", isNothing prev) ]
            , key_ ("loop-" <> ms tick)
            , P.aria_ "label" (translate ctx LoopLabel)
            ]
            [ stage "action" (maybe "…" (ms . show . fst) prev)
            , stage "update" (maybe "…" (clause . fst) prev)
            , stage "model" (maybe (ms n) (\(_, was) -> ms was <> " → " <> ms n) prev)
            , stage "view" ("text " <> ms (show (show n)))
            ]
        , H.p_ [ P.class_ "loop-hint" ] [ t ctx (if isNothing prev then LoopHint else LoopDone) ]
        ]

    stage :: MisoString -> MisoString -> View Ctx () Loop CounterAction
    stage label value =
      H.li_ [ P.class_ "loop-stage" ]
        [ H.span_ [ P.class_ "loop-label" ] [ text label ]
        , H.code_ [ P.class_ "loop-value" ] [ text value ]
        ]
-----------------------------------------------------------------------------
-- The getting-started terminal: MicroHs (the miso CLI) or GHC (nix), with a
-- copy-to-clipboard button for the commands of the tab shown --------------
-----------------------------------------------------------------------------
data Toolchain = MicroHs | GHC
  deriving (Show, Eq, Enum, Bounded)
-----------------------------------------------------------------------------
installCmds :: Toolchain -> [MisoString]
installCmds = \case
  MicroHs ->
    [ "curl -fsSL https://haskell-miso.org/download | sh"
    ]
  GHC ->
    [ "git clone https://github.com/haskell-miso/miso-sampler && cd miso-sampler"
    , "nix develop .#wasm --command bash -c 'make all && make serve'"
    ]
-----------------------------------------------------------------------------
installNote :: Toolchain -> View Ctx () Term TermAction
installNote = \case
  MicroHs -> vfrag
    [ H.a_ [ P.href_ "https://cli.haskell-miso.org", P.target_ "_blank", P.rel_ "noopener" ] [ "The miso CLI" ]
    , ": one binary with MicroHs inside, no GHC. Browser builds need "
    , H.a_ [ P.href_ "https://emscripten.org", P.target_ "_blank", P.rel_ "noopener" ] [ "emscripten" ]
    , "."
    ]
  GHC -> vfrag
    [ "The GHC WebAssembly backend, from "
    , H.a_ [ P.href_ "https://nixos.org", P.target_ "_blank", P.rel_ "noopener" ] [ "nix" ]
    , ", building the sampler app."
    ]
-----------------------------------------------------------------------------
data Term = Term
  { _termTab    :: Toolchain
  , _termCopied :: Bool
  } deriving (Show, Eq)
-----------------------------------------------------------------------------
termTab :: Lens Term Toolchain
termTab = lens _termTab $ \m x -> m { _termTab = x }
-----------------------------------------------------------------------------
termCopied :: Lens Term Bool
termCopied = lens _termCopied $ \m x -> m { _termCopied = x }
-----------------------------------------------------------------------------
data TermAction = PickTab Toolchain | CopyCmds Toolchain | Copied | CopyFailed | CopyDone
  deriving (Show, Eq)
-----------------------------------------------------------------------------
heroTerminal :: Component Ctx () Term TermAction
heroTerminal = component (Term MicroHs False) update view
  where
    update = \case
      PickTab tc  -> termTab .= tc
      CopyCmds tc -> copyClipboard (MS.intercalate "\n" (installCmds tc)) Copied (const CopyFailed)
      Copied      -> do
        termCopied .= True
        io (threadDelay 1600000 >> pure CopyDone)
      CopyFailed  -> pure ()
      CopyDone    -> termCopied .= False

    view Term {..} =
      H.div_ [ P.class_ "hero-install" ]
        [ H.div_ [ P.class_ "hero-tabs", P.role_ "tablist", P.aria_ "label" "Toolchain" ]
            [ H.button_
                [ P.classList_ [ ("hero-tab", True), ("active", tc == _termTab) ]
                , P.type_ "button", P.role_ "tab"
                , P.aria_ "selected" (if tc == _termTab then "true" else "false")
                , E.onClick (PickTab tc)
                ]
                [ text (ms (show tc)) ]
            | tc <- [ minBound .. maxBound ]
            ]
        , H.button_
            [ P.classList_ [ ("hero-copy", True), ("copied", _termCopied) ]
            , P.type_ "button", E.onClick (CopyCmds _termTab)
            , P.aria_ "label" "Copy commands", P.title_ "Copy"
            ]
            [ if _termCopied then checkIcon else copyIcon ]
        , H.span_
            [ P.classList_ [ ("copy-toast", True), ("show", _termCopied) ]
            , P.role_ "status"
            ]
            [ checkIcon, "Copied" ]
        , H.div_ [ P.class_ "hero-install-cmds", P.role_ "tabpanel" ]
            [ H.div_ [ P.class_ "hero-install-line", key_ (ms (show _termTab) <> cmd) ]
                [ H.span_ [ P.class_ "hero-install-prompt" ] [ "$" ]
                , H.code_ [] [ text cmd ]
                ]
            | cmd <- installCmds _termTab
            ]
        , H.p_ [ P.class_ "hero-install-note" ] [ installNote _termTab ]
        ]
-----------------------------------------------------------------------------
-- The GitHub star count, fetched client-side on mount ------------------------
-----------------------------------------------------------------------------
newtype Stars = Stars Int
-----------------------------------------------------------------------------
instance FromJSON Stars where
  parseJSON = withObject "repo" $ \o -> Stars <$> o .: "stargazers_count"
-----------------------------------------------------------------------------
data StarsAction
  = FetchStars
  | GotStars Int
  | StarsFailed
-----------------------------------------------------------------------------
heroStars :: Component Ctx () (Maybe Int) StarsAction
heroStars = (component Nothing update view) { mount = Just FetchStars }
  where
    update = \case
      FetchStars ->
        getJSON "https://api.github.com/repos/dmjio/miso" []
          (\r -> case body r of Stars n -> GotStars n)
          (\(_ :: Response MisoString) -> StarsFailed)
      GotStars n  -> this .= Just n
      StarsFailed -> pure ()

    -- rendered (invisibly) even before the count arrives, so the hero
    -- doesn't reflow when the badge fades in
    view stars =
      H.a_
        [ P.classList_ [ ("hero-stars", True), ("show", isJust stars) ]
        , P.href_ "https://github.com/dmjio/miso"
        , P.target_ "_blank", P.rel_ "noopener"
        , P.aria_ "label" "Star miso on GitHub"
        ]
        [ iconStar
        , H.span_ [ P.class_ "hero-stars-count" ] [ text (maybe "" formatStars stars) ]
        ]

    -- 5843 -> "5.8k"
    formatStars :: Int -> MisoString
    formatStars n
      | n < 1000  = ms n
      | tenths == 0 = ms (n `div` 1000) <> "k"
      | otherwise   = ms (n `div` 1000) <> "." <> ms tenths <> "k"
      where
        tenths = (n `mod` 1000) `div` 100
-----------------------------------------------------------------------------
-- The interactive logo -------------------------------------------------------
-----------------------------------------------------------------------------
data LogoModel
  = LogoModel
  { _pointer  :: (Double, Double)   -- normalised -1..1
  , _viewport :: (Int, Int)
  , _moved    :: Bool               -- has the pointer moved yet?
  } deriving (Show, Eq)
-----------------------------------------------------------------------------
pointer :: Lens LogoModel (Double, Double)
pointer = lens _pointer $ \m x -> m { _pointer = x }
-----------------------------------------------------------------------------
viewport :: Lens LogoModel (Int, Int)
viewport = lens _viewport $ \m x -> m { _viewport = x }
-----------------------------------------------------------------------------
moved :: Lens LogoModel Bool
moved = lens _moved $ \m x -> m { _moved = x }
-----------------------------------------------------------------------------
data LogoAction
  = Measure
  | Measured Int Int
  | PointerAt (Double, Double)
  deriving (Show, Eq)
-----------------------------------------------------------------------------
heroLogo :: Component Ctx () LogoModel LogoAction
heroLogo = (component (LogoModel (0, 0) (1, 1) False) update view)
  { mount = Just Measure
  , subs =
      [ windowCoordsSub PointerAt
      , windowSub "resize" emptyDecoder (const Measure)
      ]
  }
  where
    update = \case
      Measure -> io (Measured <$> windowInnerWidth <*> windowInnerHeight)
      Measured w h -> viewport .= (max 1 w, max 1 h)
      PointerAt (x, y) -> do
        (w, h) <- use viewport
        let nx = clamp ((x / fromIntegral w) * 2 - 1)
            ny = clamp ((y / fromIntegral h) * 2 - 1)
        pointer .= (nx, ny)
        moved .= True

    clamp = max (-1) . min 1

    view m =
      let (nx, ny) = m ^. pointer
          -- the glow drifts the opposite way for parallax
          glow =
            [ CSS.transforms [ CSS.translate3d (pxD (negate nx * 24)) (pxD (negate ny * 24)) (CSS.px 0) ]
            , CSS.transition_ "transform" (CSS.ms 520) easeOut
            ]
      in H.div_
          [ P.classList_ [ ("hero-logo", True), ("live", m ^. moved) ] ]
          [ H.div_ [ P.class_ "hero-logo-glow", CSS.style_ glow ] []
          , H.div_ [ P.class_ "hero-logo-float" ]
              [ H.div_ [ P.class_ "hero-logo-tilt", CSS.style_ (logoTilt nx ny) ]
                  [ H.div_ [ P.class_ "hero-logo-ring" ] []
                  , H.div_ [ P.classes_ [ "hero-logo-ring", "hero-logo-ring-b" ] ] []
                  , logoMarkGradient [ P.class_ "hero-logo-mark" ]
                  ]
              ]
          ]

    pxD :: Double -> MisoString
    pxD d = CSS.px (round d)
-----------------------------------------------------------------------------
-- Platform pillars ------------------------------------------------------------
-----------------------------------------------------------------------------
pillars :: Ctx -> View Ctx () () Nav
pillars ctx =
  H.section_ [ P.class_ "pillars" ]
    [ pillarCard [ "pillar-web" ] iconGlobe (t ctx PillarWeb) [ t ctx PillarWebDesc ] Nothing $
        stretchedLink [ P.href_ (routeHref (docsPage "installation")), E.onClickPrevent (Go (docsPage "installation")) ]
    , pillarCard [ "pillar-mobile" ] iconNative (t ctx PillarMobile)
        [ t ctx PillarMobileDesc, " "
        , H.a_ [ P.class_ "pillar-inline-link", P.href_ "https://lynxjs.org", P.target_ "_blank", P.rel_ "noopener" ] [ "LynxJS.org" ]
        , t ctx PillarMobileDescEnd, " "
        , H.a_
            [ P.class_ "pillar-inline-link"
            , P.href_ (routeHref (nativePage "overview"))
            , E.onClickPrevent (Go (nativePage "overview"))
            ] [ t ctx PillarMobileSee ]
        , t ctx PillarMobileSeeEnd
        ] Nothing $
        stretchedLink [ P.href_ (routeHref (nativePage "overview")), E.onClickPrevent (Go (nativePage "overview")) ]
    , "desktop-pillar" +> desktopPillar
    ]
-----------------------------------------------------------------------------
-- | A platform card. The card is clicked through a stretched overlay element
-- (the last argument), so the description can carry real inline links
-- without nesting one interactive element inside another.
pillarCard
  :: [MisoString]                   -- ^ classes, on top of @pillar@
  -> View Ctx props model action          -- ^ icon
  -> View Ctx props model action          -- ^ title
  -> [View Ctx props model action]        -- ^ description
  -> Maybe (View Ctx props model action)  -- ^ badge
  -> View Ctx props model action          -- ^ the stretched click target
  -> View Ctx props model action
pillarCard classes icon title descViews badge target =
  H.article_ [ P.classes_ ("pillar" : classes) ]
    [ target
    , H.div_ [ P.class_ "pillar-top" ]
        [ H.div_ [ P.class_ "pillar-icon" ] [ icon ]
        , case badge of
            Just b  -> H.span_ [ P.class_ "pillar-badge" ] [ b ]
            Nothing -> vfrag []
        ]
    , H.h3_ [] [ title ]
    , H.p_ [] descViews
    , H.span_ [ P.class_ "pillar-more" ] [ "→" ]
    ]
-----------------------------------------------------------------------------
stretchedLink :: [Attribute model action] -> View Ctx props model action
stretchedLink attrs = H.a_ ( P.class_ "pillar-link" : attrs ) []
-----------------------------------------------------------------------------
-- The desktop card: Lynxtron has not shipped, so the card itself goes
-- nowhere (only the inline "Lynxtron" link in the description does).
-- Clicking it shakes it left and right instead — a head shaken "no". It is
-- its own component so that a shake only re-renders this one card.
-----------------------------------------------------------------------------
data ShakeAction = Shake
  deriving (Show, Eq)
-----------------------------------------------------------------------------
-- | 'Nothing' until the card is first clicked, then the parity of the click.
type Shaking = Maybe Bool
-----------------------------------------------------------------------------
desktopPillar :: Component Ctx () Shaking ShakeAction
desktopPillar = (component Nothing update view) { useContext = True }
  where
    -- A CSS animation only restarts when its animation-name changes, so
    -- every click flips between two classes running identical keyframes
    -- ('Site.Styles.shakeNo'). Clicking mid-shake therefore starts it over
    -- rather than doing nothing.
    update Shake = this %= Just . maybe False not

    view shaking = vcontext $ \ctx ->
      pillarCard
        ("pillar-desktop" : shakeClass shaking)
        iconMonitor
        (t ctx PillarDesktop)
        [ H.a_
            [ P.class_ "pillar-inline-link"
            , P.href_ "https://lynxjs.org/next/lynxtron/"
            , P.target_ "_blank"
            , P.rel_ "noopener"
            ] [ "Lynxtron" ]
        , " ", t ctx PillarDesktopDesc
        ]
        (Just (t ctx PillarComingSoon))
        (H.button_
          [ P.class_ "pillar-link"
          , P.type_ "button"
          , P.aria_ "label" (translate ctx PillarDesktop <> " — " <> translate ctx PillarComingSoon)
          , E.onClick Shake
          ] [])

    shakeClass :: Shaking -> [MisoString]
    shakeClass = \case
      Nothing    -> []
      Just False -> [ "pillar-shake-a" ]
      Just True  -> [ "pillar-shake-b" ]
-----------------------------------------------------------------------------
-----------------------------------------------------------------------------
-- One component, every screen ------------------------------------------------
-----------------------------------------------------------------------------
targets :: Ctx -> View Ctx () () Nav
targets ctx =
  H.section_ [ P.class_ "targets" ]
    [ sectionHead ctx "order :: Component Ctx () [Topping] OrderAction" (Just orderSource)
        [ t ctx TargetsTitle ] [ t ctx TargetsSubtitle ]
    , "order-demo" +> order
    , lynxQuote
    ]
-----------------------------------------------------------------------------
data Screen = Browser | Phone | Desktop
  deriving (Show, Eq)
-----------------------------------------------------------------------------
-- >>> order
data OrderAction = Toggle Topping

-- A bowl of ramen and its toppings: one model, one update, one view.
order :: Component Ctx () [Topping] OrderAction
order = component [ Egg, Nori ] update view
  where
    update (Toggle topping) = this %= toggle topping

    toggle topping picked
      | topping `elem` picked = filter (/= topping) picked
      | otherwise             = picked ++ [ topping ]

    -- The same view, drawn on three screens. They share the model, so a
    -- topping added on one is on all of them.
    view picked =
      H.div_ [ P.class_ "frames" ]
        [ frame Browser picked
        , frame Phone picked
        , frame Desktop picked
        ]
-- <<< order
-----------------------------------------------------------------------------
orderSource :: MisoString
orderSource = """
  data OrderAction = Toggle Topping

  -- A bowl of ramen and its toppings: one model, one update, one view.
  order :: Component Ctx () [Topping] OrderAction
  order = component [ Egg, Nori ] update view
    where
      update (Toggle topping) = this %= toggle topping

      toggle topping picked
        | topping `elem` picked = filter (/= topping) picked
        | otherwise             = picked ++ [ topping ]

      -- The same view, drawn on three screens. They share the model, so a
      -- topping added on one is on all of them.
      view picked =
        H.div_ [ P.class_ "frames" ]
          [ frame Browser picked
          , frame Phone picked
          , frame Desktop picked
          ]
  """
-----------------------------------------------------------------------------
-- | A device around the order. The desktop one is not for sale yet
-- (Lynxtron has not shipped), so it shows the order but takes no clicks.
frame :: Screen -> [Topping] -> View Ctx () [Topping] OrderAction
frame screen picked =
  H.figure_ [ P.classes_ [ "frame", frameClass ] ]
    [ H.div_ [ P.class_ "frame-chrome", P.aria_ "hidden" "true" ] chrome
    , H.div_ [ P.class_ "frame-screen" ]
        [ bowl picked
        , H.p_ [ P.class_ "order-line" ] [ text (MS.intercalate " + " ("miso ramen" : map toppingName picked)) ]
        , H.div_ [ P.class_ "order-toggles" ] (map chip toppings)
        ]
    ]
  where
    live = screen /= Desktop

    frameClass :: MisoString
    frameClass = case screen of
      Browser -> "frame-browser"
      Phone   -> "frame-phone"
      Desktop -> "frame-desktop"

    chrome = case screen of
      Browser -> dots ++ [ H.span_ [ P.class_ "frame-url" ] [ "localhost:8000" ] ]
      Phone   -> [ H.span_ [ P.class_ "frame-notch" ] [] ]
      Desktop -> dots ++ [ H.span_ [ P.class_ "frame-url" ] [ "Lynxtron" ] ]

    dots = [ H.span_ [ P.class_ "dot" ] [], H.span_ [ P.class_ "dot" ] [], H.span_ [ P.class_ "dot" ] [] ]

    chip topping =
      H.button_
        ( [ P.classList_ [ ("order-chip", True), ("on", topping `elem` picked) ]
          , P.type_ "button"
          , P.aria_ "pressed" (if topping `elem` picked then "true" else "false")
          ]
       ++ ( if live then [ E.onClick (Toggle topping) ] else [ P.disabled_ ] )
        )
        [ text (toppingName topping) ]
-----------------------------------------------------------------------------
-- | The Lynx team's post announcing Haskell support, as one line. The whole
-- line is a link to the post on X.
lynxQuote :: View Ctx props model action
lynxQuote =
  H.a_
    [ P.class_ "lynx-quote"
    , P.href_ "https://x.com/LynxJS_org/status/2094571507418837260"
    , P.target_ "_blank", P.rel_ "noopener"
    , P.aria_ "label" "Read the post from Lynx on X"
    ]
    [ H.img_
        [ P.class_ "lynx-quote-avatar", P.src_ "/assets/lynx/lynx-avatar.jpg", P.alt_ ""
        , P.width_ "40", P.height_ "40", P.loading_ "lazy"
        ]
    , H.span_ [ P.class_ "lynx-quote-body" ]
        [ H.span_ [ P.class_ "lynx-quote-text" ]
            [ "“Did you know? You can now build native mobile apps with Lynx in… "
            , H.strong_ [] [ "Haskell" ], "! Thanks to Miso”"
            ]
        , H.span_ [ P.class_ "lynx-quote-who" ]
            [ "Lynx", iconVerified, " @LynxJS_org · "
            , H.time_ [ textProp "datetime" "2026-08-31" ] [ "August 31, 2026" ]
            ]
        ]
    , H.span_ [ P.class_ "lynx-quote-x" ] [ iconX ]
    ]
-----------------------------------------------------------------------------
-- What's in the bowl -------------------------------------------------------
-----------------------------------------------------------------------------
-- >>> features
features :: Ctx -> View Ctx () () Nav
features ctx =
  H.section_ [ P.class_ "features" ]
    [ H.div_ [ P.class_ "features-bowl" ] [ bowl toppings ]
    , sectionHead ctx "features :: Ctx -> View Ctx () () Nav" (Just featuresSource)
        [ t ctx FeaturesTitle ] [ t ctx FeaturesSubtitle ]
    , H.div_ [ P.class_ "ingredients" ]
        [ ingredients "view" GroupView
            [ (FeatVdom, FeatVdomDesc, docsPage "view-dsl")
            , (FeatDsl, FeatDslDesc, docsPage "styles")
            , (FeatSsr, FeatSsrDesc, docsPage "html-and-prerendering")
            ]
        , ingredients "update" GroupUpdate
            [ (FeatEffects, FeatEffectsDesc, docsPage "effects")
            , (FeatNet, FeatNetDesc, docsPage "subscriptions")
            , (FeatFfi, FeatFfiDesc, docsPage "javascript-edsl")
            ]
        , ingredients "component" GroupComponent
            [ (FeatComponents, FeatComponentsDesc, docsPage "components")
            , (FeatReact, FeatReactDesc, docsPage "context")
            , (FeatRouter, FeatRouterDesc, docsPage "routing")
            ]
        , ingredients "runtime" GroupRuntime
            [ (FeatEvents, FeatEventsDesc, docsPage "events")
            , (FeatNative, FeatNativeDesc, nativePage "overview")
            , (FeatZeroDeps, FeatZeroDepsDesc, docsPage "installation")
            ]
        ]
    ]
  where
    -- the features are grouped by the part of a Component they belong to
    ingredients name gloss items =
      H.div_ [ P.class_ "ingredient-group" ]
        [ H.h3_ [] [ H.code_ [] [ text name ] ]
        , H.p_ [ P.class_ "ingredient-gloss" ] [ t ctx gloss ]
        , H.ul_ [] (map ingredient items)
        ]

    ingredient (title, desc, route) =
      H.li_ []
        [ H.a_
            [ P.class_ "ingredient", P.href_ (routeHref route), E.onClickPrevent (Go route) ]
            [ H.strong_ [] [ t ctx title ]
            , H.span_ [] [ t ctx desc ]
            ]
        ]
-- <<< features
-----------------------------------------------------------------------------
featuresSource :: MisoString
featuresSource = """
  features :: Ctx -> View Ctx () () Nav
  features ctx =
    H.section_ [ P.class_ "features" ]
      [ H.div_ [ P.class_ "features-bowl" ] [ bowl toppings ]
      , sectionHead ctx "features :: Ctx -> View Ctx () () Nav" (Just featuresSource)
          [ t ctx FeaturesTitle ] [ t ctx FeaturesSubtitle ]
      , H.div_ [ P.class_ "ingredients" ]
          [ ingredients "view" GroupView
              [ (FeatVdom, FeatVdomDesc, docsPage "view-dsl")
              , (FeatDsl, FeatDslDesc, docsPage "styles")
              , (FeatSsr, FeatSsrDesc, docsPage "html-and-prerendering")
              ]
          , ingredients "update" GroupUpdate
              [ (FeatEffects, FeatEffectsDesc, docsPage "effects")
              , (FeatNet, FeatNetDesc, docsPage "subscriptions")
              , (FeatFfi, FeatFfiDesc, docsPage "javascript-edsl")
              ]
          , ingredients "component" GroupComponent
              [ (FeatComponents, FeatComponentsDesc, docsPage "components")
              , (FeatReact, FeatReactDesc, docsPage "context")
              , (FeatRouter, FeatRouterDesc, docsPage "routing")
              ]
          , ingredients "runtime" GroupRuntime
              [ (FeatEvents, FeatEventsDesc, docsPage "events")
              , (FeatNative, FeatNativeDesc, nativePage "overview")
              , (FeatZeroDeps, FeatZeroDepsDesc, docsPage "installation")
              ]
          ]
      ]
    where
      -- the features are grouped by the part of a Component they belong to
      ingredients name gloss items =
        H.div_ [ P.class_ "ingredient-group" ]
          [ H.h3_ [] [ H.code_ [] [ text name ] ]
          , H.p_ [ P.class_ "ingredient-gloss" ] [ t ctx gloss ]
          , H.ul_ [] (map ingredient items)
          ]

      ingredient (title, desc, route) =
        H.li_ []
          [ H.a_
              [ P.class_ "ingredient", P.href_ (routeHref route), E.onClickPrevent (Go route) ]
              [ H.strong_ [] [ t ctx title ]
              , H.span_ [] [ t ctx desc ]
              ]
          ]
  """
-----------------------------------------------------------------------------
-- The arcade: the examples, played in place -------------------------------
-----------------------------------------------------------------------------
arcadeSection :: Ctx -> View Ctx () () Nav
arcadeSection ctx =
  H.section_ [ P.class_ "ecosystem" ]
    [ sectionHead ctx "arcade :: Component Ctx () (Maybe MisoString) ArcadeAction" (Just arcadeSource)
        [ t ctx EcoTitle ] [ t ctx EcoSubtitle ]
    , "arcade" +> arcade
    , H.div_ [ P.class_ "eco-cta" ]
        [ H.a_
            [ P.classes_ [ "btn", "btn-ghost" ], P.href_ (routeHref Examples), E.onClickPrevent (Go Examples) ]
            [ t ctx EcoAll, H.span_ [ P.class_ "btn-arrow" ] [ "→" ] ]
        ]
    ]
-----------------------------------------------------------------------------
-- | The games on the shelf: those of the examples page that play well in a
-- small frame, with the pointer or a finger.
games :: [Example]
games =
  [ game
  | (category, examples) <- catalogue
  , category == ExCatGames
  , game <- examples
  , exName game `elem` shelf
  , isJust (exLive game)
  ]
  where
    shelf :: [MisoString]
    shelf = [ "chess", "solitaire", "2048", "minesweeper", "sudoku", "tetris" ]
-----------------------------------------------------------------------------
-- >>> arcade
data ArcadeAction = Insert MisoString | Eject

-- The model is the name of the game in the machine, if there is one.
arcade :: Component Ctx () (Maybe MisoString) ArcadeAction
arcade = (component Nothing update view) { useContext = True }
  where
    update = \case
      Insert name -> this .= Just name
      Eject       -> this .= Nothing

    view playing = vcontext $ \ctx ->
      H.div_ [ P.class_ "arcade" ]
        [ H.div_ [ P.class_ "arcade-screen" ]
            [ arcadeScreen ctx [ game | game <- games, Just (exName game) == playing ] ]
        , H.div_ [ P.class_ "arcade-shelf" ]
            [ cartridge playing game | game <- games ]
        ]
-- <<< arcade
-----------------------------------------------------------------------------
arcadeSource :: MisoString
arcadeSource = """
  data ArcadeAction = Insert MisoString | Eject

  -- The model is the name of the game in the machine, if there is one.
  arcade :: Component Ctx () (Maybe MisoString) ArcadeAction
  arcade = (component Nothing update view) { useContext = True }
    where
      update = \\case
        Insert name -> this .= Just name
        Eject       -> this .= Nothing

      view playing = vcontext $ \\ctx ->
        H.div_ [ P.class_ "arcade" ]
          [ H.div_ [ P.class_ "arcade-screen" ]
              [ arcadeScreen ctx [ game | game <- games, Just (exName game) == playing ] ]
          , H.div_ [ P.class_ "arcade-shelf" ]
              [ cartridge playing game | game <- games ]
          ]
  """
-----------------------------------------------------------------------------
-- | The screen: an invitation when the machine is empty, otherwise the game
-- itself (its live demo, which is a miso app on its own page) with links to
-- that page and to its source. The frame is only made once a game is
-- picked, so the page loads none of them up front.
arcadeScreen :: Ctx -> [Example] -> View Ctx () (Maybe MisoString) ArcadeAction
arcadeScreen ctx = \case
  (Example {..} : _) ->
    vfrag
      [ H.iframe_
          [ P.class_ "arcade-frame", key_ exName
          , P.src_ (maybe exRepo id exLive), P.title_ exName, P.loading_ "lazy"
          ] []
      , H.div_ [ P.class_ "arcade-bar" ]
          [ H.span_ [ P.class_ "arcade-now" ] [ text exEmoji, " ", text exName ]
          , H.a_ [ P.href_ (maybe exRepo id exLive), P.target_ "_blank", P.rel_ "noopener" ] [ iconExternal, t ctx ArcadeFull ]
          , H.a_ [ P.href_ exRepo, P.target_ "_blank", P.rel_ "noopener" ] [ iconGitHub, t ctx ExSource ]
          , H.button_ [ P.class_ "arcade-eject", P.type_ "button", E.onClick Eject ] [ t ctx ArcadeEject ]
          ]
      ]
  [] ->
    H.div_ [ P.class_ "arcade-idle" ]
      [ H.p_ [ P.class_ "arcade-title" ] [ t ctx ArcadeIdleTitle ]
      , H.p_ [] [ t ctx ArcadeIdleBody ]
      ]
-----------------------------------------------------------------------------
cartridge :: Maybe MisoString -> Example -> View Ctx () (Maybe MisoString) ArcadeAction
cartridge playing Example {..} =
  H.button_
    [ P.classList_ [ ("cartridge", True), ("in", inserted) ]
    , P.type_ "button"
    , P.aria_ "pressed" (if inserted then "true" else "false")
    , E.onClick (if inserted then Eject else Insert exName)
    ]
    [ H.span_ [ P.class_ "cartridge-emoji", P.aria_ "hidden" "true" ] [ text exEmoji ]
    , text exName
    ]
  where
    inserted = playing == Just exName
-----------------------------------------------------------------------------
-- Timeline -----------------------------------------------------------------
-----------------------------------------------------------------------------
timeline :: Ctx -> View Ctx () () Nav
timeline ctx =
  H.section_ [ P.class_ "timeline-section" ]
    [ sectionHead ctx "timeline :: Ctx -> View Ctx () () Nav" Nothing
        [ t ctx TimelineTitle ] [ t ctx TimelineSubtitle ]
    , H.div_ [ P.class_ "timeline" ]
        [ item "2016" "Launched"
            [ dlink (docsPage "view-dsl") "Virtual DOM"
            , dlink (docsPage "events") "Event delegation"
            , dlink (docsPage "html-and-prerendering") "Hydration"
            ]
        , milestone "2016 to 2024: eight years in production"
        , item "2024" "Components"
            [ dlink (docsPage "installation") "Web Assembly"
            , dlink (docsPage "internals") "TypeScript"
            , dlink (docsPage "components") "VComp"
            ]
        , item "2025" "React Summit"
            [ H.a_
                [ P.href_ "https://youtu.be/l2dByiwiQcM?si=3IghUTRryYAyb7SK&t=1712"
                , P.target_ "_blank", P.rel_ "noopener" ]
                [ "LynxJS: Unlock Native for More" ]
            , dlink (nativePage "overview") "Native mobile"
            ]
        , item "2026" "React API"
            [ dlink (docsPage "props") "Props"
            , dlink (docsPage "fragments") "Fragment"
            , dlink (docsPage "context") "Context"
            , dlink (nativePage "dual-thread") "Dual Thread"
            , dlink (docsPage "cli") "MicroHs"
            ]
        ]
    ]
  where
    item year title bullets =
      H.div_ [ P.class_ "timeline-item" ]
        [ H.span_ [ P.class_ "timeline-dot" ] []
        , H.span_ [ P.class_ "timeline-year" ] [ year ]
        , H.h3_ [] [ title ]
        , H.ul_ [] [ H.li_ [] [ bullet ] | bullet <- bullets ]
        ]
    milestone note =
      H.div_ [ P.class_ "timeline-item milestone" ]
        [ H.span_ [ P.class_ "timeline-dot" ] []
        , H.p_ [ P.class_ "timeline-note" ] [ note ]
        ]
    dlink route label =
      H.a_ [ P.href_ (routeHref route), E.onClickPrevent (Go route) ] [ label ]
-----------------------------------------------------------------------------
-- Generative AI ----------------------------------------------------------------------
-----------------------------------------------------------------------------
aiSection :: Ctx -> View Ctx () () Nav
aiSection ctx =
  H.section_ [ P.class_ "ai-section" ]
    [ H.div_ [ P.class_ "ai-card" ]
        [ H.span_ [ P.class_ "ai-sparkle", P.aria_ "hidden" "true" ] [ "✦" ]
        , H.h2_ [] [ t ctx AiTitle ]
        , H.p_ []
            [ "A simple API ideal for coding agents like "
            , H.a_ [ P.href_ "https://www.anthropic.com/claude", P.target_ "_blank", P.rel_ "noopener" ] [ "Claude" ]
            , ", "
            , H.a_ [ P.href_ "https://openai.com/codex", P.target_ "_blank", P.rel_ "noopener" ] [ "Codex" ]
            , ", and "
            , H.a_ [ P.href_ "https://www.kimi.com", P.target_ "_blank", P.rel_ "noopener" ] [ "Kimi K3" ]
            , ", etc."
            ]
        , H.a_
            [ P.class_ "ai-badge"
            , P.href_ "https://github.com/haskell-miso/haskell-miso.org", P.target_ "_blank", P.rel_ "noopener" ]
            [ "✦ ", t ctx AiBadge ]
        ]
    ]
-----------------------------------------------------------------------------
