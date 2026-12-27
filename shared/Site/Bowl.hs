-----------------------------------------------------------------------------
-- | A bowl of miso ramen, inline as SVG.
--
-- The site's illustration: it replaces the emoji that used to stand in for
-- the name. The toppings are data, so the same drawing is also the view of
-- the order demo on "Site.Home", where each topping is toggled on and off.
-- Colours that follow the theme are set from @static/style.css@ by class;
-- the food keeps its own colours in both themes.
module Site.Bowl
  ( Topping (..)
  , toppings
  , toppingName
  , bowl
  ) where
-----------------------------------------------------------------------------
import           Miso (View)
import           Miso.String (MisoString)
import qualified Miso.Html.Property as P
import qualified Miso.Svg.Element as S
import qualified Miso.Svg.Property as SP
-----------------------------------------------------------------------------
data Topping
  = Egg
  | Nori
  | Corn
  | Scallion
  | Naruto
  deriving (Show, Eq, Enum, Bounded)
-----------------------------------------------------------------------------
-- | Every topping, in the order they are drawn and listed.
toppings :: [Topping]
toppings = [ minBound .. maxBound ]
-----------------------------------------------------------------------------
toppingName :: Topping -> MisoString
toppingName = \case
  Egg      -> "egg"
  Nori     -> "nori"
  Corn     -> "corn"
  Scallion -> "scallion"
  Naruto   -> "naruto"
-----------------------------------------------------------------------------
-- | The bowl, with the toppings given. Drawn back to front: steam, the
-- broth's surface, noodles, toppings, then the front of the bowl.
bowl :: [Topping] -> View context props model action
bowl on =
  S.svg_
    [ SP.viewBox_ "0 0 200 170"
    , P.class_ "bowl"
    , P.role_ "img"
    , P.aria_ "label" "A bowl of miso ramen"
    ]
    ( steam
   ++ [ S.ellipse_ [ P.class_ "bowl-broth", SP.cx_ "100", SP.cy_ "78", SP.rx_ "84", SP.ry_ "20" ] ]
   ++ noodles
   ++ concat [ topping tp | tp <- toppings, tp `elem` on ]
   ++ [ S.path_
          [ P.class_ "bowl-body"
          , SP.d_ "M16 78 A84 20 0 0 0 184 78 C184 128 148 152 100 152 C52 152 16 128 16 78 Z"
          ]
      , S.path_ [ P.class_ "bowl-band", SP.d_ "M24 106 Q100 136 176 106" ]
      , S.path_ [ P.class_ "bowl-foot", SP.d_ "M78 150 h44 q4 0 4 4 v3 q0 4 -4 4 h-44 q-4 0 -4 -4 v-3 q0 -4 4 -4 Z" ]
      ]
    )
-----------------------------------------------------------------------------
steam :: [View context props model action]
steam =
  [ S.path_ [ P.class_ "steam steam-1", SP.d_ "M66 46 q-9 -9 0 -18 t0 -18" ]
  , S.path_ [ P.class_ "steam steam-2", SP.d_ "M100 42 q-9 -9 0 -18 t0 -18" ]
  , S.path_ [ P.class_ "steam steam-3", SP.d_ "M134 46 q-9 -9 0 -18 t0 -18" ]
  ]
-----------------------------------------------------------------------------
noodles :: [View context props model action]
noodles =
  [ S.path_ [ P.class_ "bowl-noodle", SP.d_ "M44 76 q11 -7 22 0 t22 0 t22 0 t22 0 t22 0" ]
  , S.path_ [ P.class_ "bowl-noodle", SP.d_ "M52 84 q11 -7 22 0 t22 0 t22 0 t22 0" ]
  , S.path_ [ P.class_ "bowl-noodle", SP.d_ "M62 70 q11 -6 22 0 t22 0 t22 0" ]
  ]
-----------------------------------------------------------------------------
topping :: Topping -> [View context props model action]
topping = \case
  Egg ->
    [ S.ellipse_ [ SP.cx_ "66", SP.cy_ "76", SP.rx_ "18", SP.ry_ "9", SP.fill_ "#fffdf6", SP.stroke_ "#e3d9c2", SP.strokeWidth_ "1" ]
    , S.ellipse_ [ SP.cx_ "66", SP.cy_ "76", SP.rx_ "8", SP.ry_ "4.5", SP.fill_ "#f59f1b" ]
    ]
  Nori ->
    [ S.path_
        [ SP.d_ "M130 40 h26 q2 0 2 2 v36 q0 2 -2 2 h-26 q-2 0 -2 -2 v-36 q0 -2 2 -2 Z"
        , SP.fill_ "#1e2a22", SP.transform_ "rotate(9 143 60)"
        ]
    ]
  Corn ->
    [ S.circle_ [ SP.cx_ (fst p), SP.cy_ (snd p), SP.r_ "3.2", SP.fill_ "#ffd24a", SP.stroke_ "#e0a81c", SP.strokeWidth_ "0.6" ]
    | p <- [ ("100", "86"), ("108", "89"), ("94", "90"), ("103", "92"), ("112", "84") ] :: [(MisoString, MisoString)]
    ]
  Scallion ->
    [ S.circle_ [ SP.cx_ (fst p), SP.cy_ (snd p), SP.r_ "3", SP.fill_ "none", SP.stroke_ "#4c9a2a", SP.strokeWidth_ "2" ]
    | p <- [ ("126", "88"), ("135", "84"), ("118", "92"), ("84", "66") ] :: [(MisoString, MisoString)]
    ]
  Naruto ->
    [ S.ellipse_ [ SP.cx_ "104", SP.cy_ "70", SP.rx_ "11", SP.ry_ "7", SP.fill_ "#fffdf6", SP.stroke_ "#e3d9c2", SP.strokeWidth_ "1" ]
    , S.path_
        [ SP.d_ "M104 70 m-5 0 a5 3.2 0 1 1 5 3.2 a2.6 1.7 0 1 1 -2.6 -1.7"
        , SP.fill_ "none", SP.stroke_ "#e8577a", SP.strokeWidth_ "1.5", SP.strokeLinecap_ "round"
        ]
    ]
-----------------------------------------------------------------------------
