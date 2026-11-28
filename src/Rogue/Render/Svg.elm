module Rogue.Render.Svg exposing (renderer, cellSize)

{-| The default rendering engine: a Shattered-Pixel-Dungeon-inspired SVG view featuring
3/4-perspective dungeon walls with cast floor shadows, region-specific masonry and grit,
recolorable pixel-art sprites for every monster/NPC/item, animated fire/ice/gas/torches/water,
combat slash & projectile VFX, one-click tile interaction, and a rich hero portrait HUD.
-}

import Html exposing (Html)
import Html.Attributes as HA
import Html.Events exposing (onClick)
import Rogue.Grid exposing (Pos)
import Rogue.Level as Level exposing (Level)
import Rogue.Render exposing (Glyph, Hud, Renderer, Scene, Vfx)
import Rogue.Sprite as Sprite
import Rogue.Tile as Tile exposing (Tile(..))
import Set exposing (Set)
import Svg exposing (Svg, circle, g, line, path, polygon, rect, svg, text_)
import Svg.Attributes as SA


cellSize : Int
cellSize =
    28


renderer : Renderer msg
renderer =
    { name = "SVG"
    , cellSize = cellSize
    , view = view
    }


view : (Pos -> msg) -> Scene -> Html msg
view onTileClick scene =
    let
        lvl =
            scene.level

        win =
            viewport scene.camera lvl.width lvl.height

        cells =
            List.concatMap
                (\vy -> List.map (\vx -> { x = vx, y = vy }) (List.range win.x0 win.x1))
                (List.range win.y0 win.y1)

        pxW =
            (win.x1 - win.x0 + 1) * cellSize

        pxH =
            (win.y1 - win.y0 + 1) * cellSize

        viewBoxStr =
            String.join " "
                [ String.fromInt (win.x0 * cellSize)
                , String.fromInt (win.y0 * cellSize)
                , String.fromInt pxW
                , String.fromInt pxH
                ]

        inWindow p =
            p.x >= win.x0 && p.x <= win.x1 && p.y >= win.y0 && p.y <= win.y1
    in
    Html.div [ HA.class "rg-gamewrap" ]
        [ Html.div [ HA.style "display" "flex", HA.style "flex-direction" "column", HA.style "gap" "8px", HA.style "max-width" "100%" ]
            [ if scene.hud.boss /= "" then
                Html.div [ HA.class "rg-boss-banner" ] [ Html.text ("⚔  " ++ scene.hud.boss ++ "  ⚔") ]

              else
                Html.text ""
            , Html.div
                [ HA.class
                    (if scene.shake then
                        "rg-mapwrap rg-shake-on"

                     else
                        "rg-mapwrap"
                    )
                ]
                [ svg
                    [ SA.viewBox viewBoxStr
                    , SA.width (String.fromInt pxW)
                    , SA.height (String.fromInt pxH)
                    , HA.style "background" "#05070c"
                    , HA.style "border" "2px solid #243044"
                    , HA.style "border-radius" "10px"
                    , HA.style "box-shadow" "0 14px 44px rgba(0,0,0,0.65)"
                    , HA.style "max-width" "100%"
                    , HA.style "height" "auto"
                    , HA.style "display" "block"
                    , HA.style "cursor" "pointer"
                    ]
                    [ g [] (List.filterMap (cellSvg onTileClick scene) cells)
                    , g [] (List.map gasSvg (List.filter (\gc -> inWindow gc.pos) scene.gas))
                    , g [] (List.filterMap (glyphSvg scene) (List.sortBy .layer (List.filter (\gl -> inWindow gl.pos) scene.glyphs)))
                    , g [] (List.map vfxSvg (List.filter (\v -> inWindow v.to || inWindow v.from) scene.vfx))
                    , g [] (List.map healthBarSvg (List.filter (\hb -> inWindow hb.pos) scene.healthBars))
                    , g [] (List.map statusMarkSvg (List.filter (\sm -> inWindow sm.pos) scene.statusMarks))
                    , ambientOverlay scene.theme win
                    , g [] (List.map popupSvg (List.filter (\pp -> inWindow pp.pos) scene.popups))
                    , cursorSvg scene.cursor
                    ]
                , lowHpVignette scene.hud
                , overlayView scene.hud
                ]
            ]
        , Html.div [ HA.style "display" "flex", HA.style "flex-direction" "column", HA.style "gap" "10px" ]
            [ hudView scene.hud
            , minimapView onTileClick scene
            ]
        ]



-- MINIMAP ----------------------------------------------------------------------------------------


minimapView : (Pos -> msg) -> Scene -> Html msg
minimapView onTileClick scene =
    let
        lvl =
            scene.level

        scale =
            if lvl.width > 56 then
                3

            else
                4

        dot ( x, y ) =
            let
                p =
                    { x = x, y = y }

                tile =
                    Level.at p lvl
            in
            if tile == Empty then
                Nothing

            else
                Just
                    (rect
                        [ SA.x (px (x * scale))
                        , SA.y (px (y * scale))
                        , SA.width (px scale)
                        , SA.height (px scale)
                        , SA.fill (minimapColor tile)
                        , onClick (onTileClick p)
                        ]
                        []
                    )

        heroDot =
            rect
                [ SA.x (px (scene.camera.x * scale - 1))
                , SA.y (px (scene.camera.y * scale - 1))
                , SA.width (px (scale + 2))
                , SA.height (px (scale + 2))
                , SA.fill "#ffe08a"
                , HA.style "pointer-events" "none"
                ]
                []
    in
    Html.div [ HA.class "rg-panel" ]
        [ Html.div [ HA.class "rg-minimap-label" ] [ Html.text "Floor Map (click to walk)" ]
        , svg
            [ SA.viewBox ("0 0 " ++ String.fromInt (lvl.width * scale) ++ " " ++ String.fromInt (lvl.height * scale))
            , SA.width (String.fromInt (lvl.width * scale))
            , SA.height (String.fromInt (lvl.height * scale))
            , HA.style "background" "#05070b"
            , HA.style "border" "1px solid #1b2433"
            , HA.style "border-radius" "6px"
            , HA.style "max-width" "100%"
            , HA.style "cursor" "pointer"
            ]
            [ g [] (List.filterMap dot (Set.toList scene.explored))
            , g [] (List.map (markerDot scale) scene.mapMarkers)
            , heroDot
            ]
        ]


markerDot : Int -> Rogue.Render.MapMarker -> Svg msg
markerDot scale m =
    rect
        [ SA.x (px (m.pos.x * scale - scale // 2))
        , SA.y (px (m.pos.y * scale - scale // 2))
        , SA.width (px (scale * 2))
        , SA.height (px (scale * 2))
        , SA.fill m.color
        , HA.style "pointer-events" "none"
        ]
        []



-- VFX, POPUPS & OVERLAYS -------------------------------------------------------------------------


vfxSvg : Vfx -> Svg msg
vfxSvg v =
    let
        fx =
            toFloat (v.from.x * cellSize + cellSize // 2)

        fy =
            toFloat (v.from.y * cellSize + cellSize // 2)

        tx =
            toFloat (v.to.x * cellSize + cellSize // 2)

        ty =
            toFloat (v.to.y * cellSize + cellSize // 2)
    in
    if v.kind == "beam" then
        g [ HA.class "rg-vfx", HA.style "pointer-events" "none" ]
            [ line
                [ SA.x1 (fc fx)
                , SA.y1 (fc fy)
                , SA.x2 (fc tx)
                , SA.y2 (fc ty)
                , SA.stroke v.color
                , SA.strokeWidth "3"
                , SA.strokeLinecap "round"
                ]
                []
            , circle [ SA.cx (fc tx), SA.cy (fc ty), SA.r "7", SA.fill v.color, SA.fillOpacity "0.55" ] []
            , circle [ SA.cx (fc tx), SA.cy (fc ty), SA.r "3.5", SA.fill "#ffffff" ] []
            ]

    else
        let
            cx =
                toFloat (v.to.x * cellSize)

            cy =
                toFloat (v.to.y * cellSize)
        in
        g [ HA.class "rg-vfx", HA.style "pointer-events" "none" ]
            [ path
                [ SA.d ("M " ++ fc (cx + 4) ++ " " ++ fc (cy + 22) ++ " Q " ++ fc (cx + 14) ++ " " ++ fc (cy + 4) ++ " " ++ fc (cx + 24) ++ " " ++ fc (cy + 7))
                , SA.fill "none"
                , SA.stroke v.color
                , SA.strokeWidth "3"
                , SA.strokeLinecap "round"
                ]
                []
            , path
                [ SA.d ("M " ++ fc (cx + 7) ++ " " ++ fc (cy + 23) ++ " Q " ++ fc (cx + 15) ++ " " ++ fc (cy + 8) ++ " " ++ fc (cx + 23) ++ " " ++ fc (cy + 10))
                , SA.fill "none"
                , SA.stroke "#ffffff"
                , SA.strokeWidth "1.3"
                , SA.strokeLinecap "round"
                ]
                []
            ]


popupSvg : Rogue.Render.Popup -> Svg msg
popupSvg pp =
    text_
        [ SA.x (px (pp.pos.x * cellSize + cellSize // 2))
        , SA.y (px (pp.pos.y * cellSize - 2))
        , SA.fill pp.color
        , SA.fontSize (px (cellSize - 10))
        , SA.fontFamily "ui-monospace, Menlo, Consolas, monospace"
        , SA.textAnchor "middle"
        , SA.dominantBaseline "central"
        , HA.style "font-weight" "800"
        , HA.style "transform-box" "fill-box"
        , HA.style "transform-origin" "center"
        , HA.style "paint-order" "stroke"
        , HA.style "stroke" "rgba(0,0,0,0.75)"
        , HA.style "stroke-width" "2.5px"
        , HA.style "animation" "rg-float 0.7s ease-out forwards"
        , HA.style "pointer-events" "none"
        ]
        [ Svg.text pp.text ]


lowHpVignette : Rogue.Render.Hud -> Html.Html msg
lowHpVignette hud =
    if hud.maxHp > 0 && hud.hp > 0 && hud.hp * 4 <= hud.maxHp then
        Html.div [ HA.class "rg-vignette" ] []

    else
        Html.text ""


healthBarSvg : Rogue.Render.HealthBar -> Svg msg
healthBarSvg hb =
    let
        w =
            cellSize - 6

        fillW =
            max 2 (round (toFloat w * clamp 0 1 hb.frac))

        color =
            if hb.ally then
                "#5dd47a"

            else if hb.frac > 0.5 then
                "#e0564b"

            else
                "#ff8a3c"
    in
    g [ HA.style "pointer-events" "none" ]
        [ rect [ SA.x (px (hb.pos.x * cellSize + 3)), SA.y (px (hb.pos.y * cellSize + 1)), SA.width (px w), SA.height "3", SA.rx "1", SA.fill "#0b0e14" ] []
        , rect [ SA.x (px (hb.pos.x * cellSize + 3)), SA.y (px (hb.pos.y * cellSize + 1)), SA.width (px fillW), SA.height "3", SA.rx "1", SA.fill color ] []
        ]


statusMarkSvg : Rogue.Render.StatusMark -> Svg msg
statusMarkSvg sm =
    let
        pip i color =
            rect
                [ SA.x (px (sm.pos.x * cellSize + 3 + i * 5))
                , SA.y (px (sm.pos.y * cellSize - 4))
                , SA.width "3.5"
                , SA.height "3.5"
                , SA.rx "1"
                , SA.fill color
                , SA.stroke "#0a0c11"
                , SA.strokeWidth "0.6"
                ]
                []
    in
    g [ HA.style "pointer-events" "none" ] (List.indexedMap pip sm.colors)


{-| Distinct visuals for crackling Fire, crystalline Ice, and billowing Gas clouds. -}
gasSvg : Rogue.Render.GasCell -> Svg msg
gasSvg gc =
    let
        cx =
            toFloat (gc.pos.x * cellSize)

        cy =
            toFloat (gc.pos.y * cellSize)
    in
    if gc.color == "#ff6a2a" then
        g [ HA.class "rg-torch", HA.style "pointer-events" "none" ]
            [ polygon
                [ SA.points
                    (String.join " "
                        [ fc (cx + 4) ++ "," ++ fc (cy + 25)
                        , fc (cx + 7) ++ "," ++ fc (cy + 9)
                        , fc (cx + 12) ++ "," ++ fc (cy + 15)
                        , fc (cx + 15) ++ "," ++ fc (cy + 4)
                        , fc (cx + 20) ++ "," ++ fc (cy + 14)
                        , fc (cx + 24) ++ "," ++ fc (cy + 8)
                        , fc (cx + 24) ++ "," ++ fc (cy + 25)
                        ]
                    )
                , SA.fill "#ff6a2a"
                , HA.style "opacity" (fc (min 0.85 (gc.alpha + 0.15)))
                ]
                []
            , polygon
                [ SA.points
                    (String.join " "
                        [ fc (cx + 8) ++ "," ++ fc (cy + 24)
                        , fc (cx + 14) ++ "," ++ fc (cy + 11)
                        , fc (cx + 20) ++ "," ++ fc (cy + 24)
                        ]
                    )
                , SA.fill "#ffe066"
                , HA.style "opacity" "0.8"
                ]
                []
            ]

    else if gc.color == "#bfe6ff" then
        g [ HA.style "pointer-events" "none" ]
            [ rect [ SA.x (fc (cx + 1)), SA.y (fc (cy + 1)), SA.width (fc (toFloat cellSize - 2)), SA.height (fc (toFloat cellSize - 2)), SA.rx "2", SA.fill "#9be0ff", HA.style "opacity" "0.32" ] []
            , line [ SA.x1 (fc (cx + 5)), SA.y1 (fc (cy + 11)), SA.x2 (fc (cx + 12)), SA.y2 (fc (cy + 4)), SA.stroke "#ffffff", SA.strokeWidth "1.4", HA.style "opacity" "0.6" ] []
            , line [ SA.x1 (fc (cx + 15)), SA.y1 (fc (cy + 23)), SA.x2 (fc (cx + 23)), SA.y2 (fc (cy + 15)), SA.stroke "#ffffff", SA.strokeWidth "1.4", HA.style "opacity" "0.5" ] []
            ]

    else
        g [ HA.style "pointer-events" "none" ]
            [ circle [ SA.cx (fc (cx + 10)), SA.cy (fc (cy + 15)), SA.r "9", SA.fill gc.color, HA.style "opacity" (fc gc.alpha) ] []
            , circle [ SA.cx (fc (cx + 19)), SA.cy (fc (cy + 13)), SA.r "8", SA.fill gc.color, HA.style "opacity" (fc (gc.alpha * 0.9)) ] []
            , circle [ SA.cx (fc (cx + 14)), SA.cy (fc (cy + 19)), SA.r "7", SA.fill gc.color, HA.style "opacity" (fc (gc.alpha * 0.85)) ] []
            ]


cursorSvg : Maybe Pos -> Svg msg
cursorSvg maybeCursor =
    case maybeCursor of
        Nothing ->
            g [] []

        Just c ->
            let
                x =
                    c.x * cellSize

                y =
                    c.y * cellSize
            in
            g [ HA.style "pointer-events" "none", HA.style "animation" "rg-pulse 0.9s ease-in-out infinite" ]
                [ rect
                    [ SA.x (px (x + 1))
                    , SA.y (px (y + 1))
                    , SA.width (px (cellSize - 2))
                    , SA.height (px (cellSize - 2))
                    , SA.fill "rgba(255,90,90,0.14)"
                    , SA.stroke "#ff5a5a"
                    , SA.strokeWidth "2"
                    , SA.rx "4"
                    ]
                    []
                , line [ SA.x1 (px (x + cellSize // 2)), SA.y1 (px (y - 3)), SA.x2 (px (x + cellSize // 2)), SA.y2 (px (y + 5)), SA.stroke "#ff5a5a", SA.strokeWidth "2" ] []
                , line [ SA.x1 (px (x + cellSize // 2)), SA.y1 (px (y + cellSize - 5)), SA.x2 (px (x + cellSize // 2)), SA.y2 (px (y + cellSize + 3)), SA.stroke "#ff5a5a", SA.strokeWidth "2" ] []
                ]


minimapColor : Tile -> String
minimapColor tile =
    case tile of
        Wall ->
            "#41506b"

        SecretDoor ->
            "#41506b"

        StairsDown ->
            "#e8c252"

        StairsUp ->
            "#5a9bff"

        Water ->
            "#27547a"

        Grass ->
            "#326636"

        LockedDoor ->
            "#d9a441"

        _ ->
            "#1c2638"


viewport : Pos -> Int -> Int -> { x0 : Int, y0 : Int, x1 : Int, y1 : Int }
viewport camera width height =
    let
        vw =
            min width 27

        vh =
            min height 19

        clampStart c span extent =
            max 0 (min (extent - span) (c - span // 2))

        x0 =
            clampStart camera.x vw width

        y0 =
            clampStart camera.y vh height
    in
    { x0 = x0, y0 = y0, x1 = x0 + vw - 1, y1 = y0 + vh - 1 }


overlayView : Hud -> Html msg
overlayView hud =
    if not hud.gameOver then
        Html.text ""

    else
        let
            ( title, color ) =
                if hud.won then
                    ( "VICTORY", "#5dd47a" )

                else
                    ( "YOU DIED", "#e0564b" )
        in
        Html.div [ HA.class "rg-banner" ]
            [ Html.div [ HA.class "rg-banner-title", HA.style "color" color ]
                [ Html.text title ]
            , Html.div [ HA.class "rg-banner-sub" ]
                [ Html.text ("Depth " ++ String.fromInt hud.depth ++ " " ++ hud.region ++ " · Level " ++ String.fromInt hud.level) ]
            , Html.div [ HA.class "rg-banner-sub" ]
                [ Html.text ("Score " ++ String.fromInt hud.score) ]
            , Html.div [ HA.class "rg-banner-sub" ]
                [ Html.text "Press R or click Restart to delve again" ]
            ]



-- 3/4-PERSPECTIVE TERRAIN ------------------------------------------------------------------------


isWallLike : Tile -> Bool
isWallLike t =
    t == Wall || t == SecretDoor


cellSvg : (Pos -> msg) -> Scene -> Pos -> Maybe (Svg msg)
cellSvg onTileClick scene p =
    let
        vis =
            visibilityAt scene ( p.x, p.y )
    in
    case vis of
        Rogue.Render.Unseen ->
            Nothing

        _ ->
            let
                tile =
                    Level.at p scene.level

                dim =
                    vis == Rogue.Render.Remembered

                visible =
                    vis == Rogue.Render.Visible

                northTile =
                    Level.at { x = p.x, y = p.y - 1 } scene.level

                southTile =
                    Level.at { x = p.x, y = p.y + 1 } scene.level

                base =
                    rect
                        [ SA.x (px (p.x * cellSize))
                        , SA.y (px (p.y * cellSize))
                        , SA.width (px cellSize)
                        , SA.height (px cellSize)
                        , SA.fill (tileColor scene.theme tile dim)
                        ]
                        []

                decor =
                    if scene.pixelArt then
                        tileDecor scene.theme tile northTile southTile p dim

                    else
                        []
            in
            Just (g [ onClick (onTileClick p) ] (base :: (decor ++ torchSvg scene tile p visible)))


torchSvg : Scene -> Tile -> Pos -> Bool -> List (Svg msg)
torchSvg scene tile p visible =
    let
        cx =
            toFloat (p.x * cellSize)

        cy =
            toFloat (p.y * cellSize)

        dly =
            HA.style "animation-delay" (fc (toFloat (modBy 23 (p.x * 7 + p.y * 13)) * -0.17) ++ "s")

        warm =
            if visible then
                Rogue.Render.torchWarmth scene.torches p

            else
                0

        glow =
            if warm > 0.04 then
                [ rect
                    [ SA.x (fc cx)
                    , SA.y (fc cy)
                    , SA.width (px cellSize)
                    , SA.height (px cellSize)
                    , SA.fill "#ff9a44"
                    , HA.class "rg-torchlight"
                    , HA.style "opacity" (fc (min 0.34 (warm * 0.32)))
                    , HA.style "pointer-events" "none"
                    , dly
                    ]
                    []
                ]

            else
                []

        flame =
            if visible && tile == Wall && Level.isTorchWall p then
                [ rect [ SA.x (fc (cx + 10)), SA.y (fc (cy + 13)), SA.width "8", SA.height "2.5", SA.fill "#3a2616", HA.style "pointer-events" "none" ] []
                , rect
                    [ SA.x (fc (cx + 12))
                    , SA.y (fc (cy + 5))
                    , SA.width "4"
                    , SA.height "8"
                    , SA.rx "2"
                    , SA.fill "#ffbe55"
                    , HA.class "rg-torch"
                    , HA.style "pointer-events" "none"
                    , dly
                    ]
                    []
                , rect
                    [ SA.x (fc (cx + 13))
                    , SA.y (fc (cy + 7))
                    , SA.width "2"
                    , SA.height "4.5"
                    , SA.rx "1"
                    , SA.fill "#fff3b0"
                    , HA.class "rg-torch"
                    , HA.style "pointer-events" "none"
                    , dly
                    ]
                    []
                ]

            else
                []
    in
    glow ++ flame


{-| 3/4-perspective dungeon tiles: walls adjacent to walkable ground to their South expose a brick
front face with top cap and cast a soft drop shadow onto the floor tile below. -}
tileDecor : Rogue.Render.Theme -> Tile -> Tile -> Tile -> Pos -> Bool -> List (Svg msg)
tileDecor theme tile northTile southTile p dim =
    let
        cx =
            toFloat (p.x * cellSize)

        cy =
            toFloat (p.y * cellSize)

        cs =
            toFloat cellSize

        f =
            if dim then
                0.5

            else
                1.0

        hash n =
            modBy n (p.x * 73 + p.y * 131 + 17)

        ov dx dy w h color op =
            rect
                [ SA.x (fc (cx + dx))
                , SA.y (fc (cy + dy))
                , SA.width (fc w)
                , SA.height (fc h)
                , SA.fill color
                , HA.style "opacity" (fc (op * f))
                , HA.style "shape-rendering" "crispEdges"
                , HA.style "pointer-events" "none"
                ]
                []

        black =
            "#000000"

        white =
            "#ffffff"

        wave dx dy w h color op =
            rect
                [ SA.x (fc (cx + dx))
                , SA.y (fc (cy + dy))
                , SA.width (fc w)
                , SA.height (fc h)
                , SA.fill color
                , HA.class "rg-water-wave"
                , HA.style "opacity" (fc (op * f))
                , HA.style "animation-delay" (fc (toFloat (hash 13) * -0.27) ++ "s")
                , HA.style "pointer-events" "none"
                ]
                []

        northShadow =
            if isWallLike northTile || northTile == Door || northTile == LockedDoor then
                [ ov 0 0 cs 4 black 0.42
                , ov 0 4 cs 2 black 0.18
                ]

            else
                []
    in
    case tile of
        Wall ->
            wallDecor theme southTile p ov black white

        SecretDoor ->
            wallDecor theme southTile p ov black white

        Floor ->
            -- Flagstone seam + subtle grit speckles + cast wall shadow
            northShadow
                ++ [ ov 0 0 cs 1 white 0.03
                   , ov 0 (cs - 1) cs 1 black 0.12
                   , ov (cs - 1) 0 1 cs black 0.1
                   , ov (toFloat (3 + hash 18)) (toFloat (5 + hash 16)) 2 2 black 0.16
                   , ov (toFloat (11 + hash 11)) (toFloat (14 + hash 9)) 2 2 white 0.055
                   , if hash 7 == 0 then
                        ov 5 11 9 1 black 0.14

                     else
                        ov 17 7 1.5 1.5 black 0.12
                   ]

        Grass ->
            northShadow
                ++ [ ov 3 12 2.5 13 "#122912" 0.65
                   , ov 7 7 3 17 "#1e4a1f" 0.75
                   , ov 12 10 2.5 14 "#143016" 0.7
                   , ov 17 6 3 18 "#2b6b2b" 0.75
                   , ov 22 11 2.5 13 "#1c421d" 0.65
                   , ov 7 6 2.5 3 "#6ad46a" 0.45
                   , ov 17 5 2.5 3 "#8ce87c" 0.5
                   , if hash 3 == 0 then
                        ov 12 8 2 2 "#ffe88a" 0.45

                     else
                        ov 22 9 2 2 "#7de07a" 0.35
                   ]

        Water ->
            northShadow
                ++ [ ov 0 0 cs cs black 0.1
                   , wave 3 8 11 1.8 "#bfe8ff" 0.24
                   , wave 13 16 11 1.8 "#bfe8ff" 0.18
                   , wave 6 22 8 1.5 white 0.13
                   ]

        Door ->
            [ ov 0 0 cs 4 black 0.4
            , ov 3 2 22 24 "#3d2614" 0.9
            , ov 5 4 18 20 "#6e4626" 0.85
            , ov 5 9 18 2 "#2a2d36" 0.85
            , ov 5 18 18 2 "#2a2d36" 0.85
            , ov 13 4 1.5 20 black 0.3
            , ov 18 13 3 3 "#ffd166" 0.95
            ]

        LockedDoor ->
            [ ov 0 0 cs 4 black 0.4
            , ov 3 2 22 24 "#3d2614" 0.95
            , ov 5 4 18 20 "#5c3b1e" 0.9
            , ov 8 4 2 20 "#7a8498" 0.85
            , ov 18 4 2 20 "#7a8498" 0.85
            , ov 10 10 8 9 "#e8b93a" 0.98
            , ov 13 13 2 4 "#1a1408" 0.95
            ]

        OpenDoor ->
            northShadow
                ++ [ ov 1 1 3.5 26 "#5e3d20" 0.9
                   , ov 23.5 1 3.5 26 "#5e3d20" 0.9
                   , ov 4.5 2 3 22 "#8a5a30" 0.7
                   ]

        StairsDown ->
            northShadow
                ++ [ ov 2 2 24 24 "#080b12" 0.85
                   , ov 4 4 20 3.5 "#d8b24c" 0.85
                   , ov 7 9.5 17 3.5 "#b89438" 0.8
                   , ov 10 15 14 3.5 "#8a6d28" 0.78
                   , ov 13 20.5 11 3.5 "#5c481a" 0.75
                   ]

        StairsUp ->
            northShadow
                ++ [ ov 2 2 24 24 "#13223d" 0.8
                   , ov 4 20 20 3.5 "#7bb2ff" 0.85
                   , ov 4 14.5 16 3.5 "#5e98f2" 0.82
                   , ov 4 9 12 3.5 "#4a80db" 0.78
                   , ov 4 3.5 8 3.5 "#b8d9ff" 0.9
                   ]

        Chasm ->
            [ ov 0 0 cs cs black 0.55
            , if northTile /= Chasm && northTile /= Empty then
                ov 0 0 cs 5 "#2d2238" 0.85

              else
                ov 4 4 20 20 black 0.45
            , ov 7 9 14 14 black 0.6
            ]

        _ ->
            []


wallDecor : Rogue.Render.Theme -> Tile -> Pos -> (Float -> Float -> Float -> Float -> String -> Float -> Svg msg) -> String -> String -> List (Svg msg)
wallDecor theme southTile p ov black white =
    let
        cs =
            toFloat cellSize

        showsFrontFace =
            not (isWallLike southTile) && southTile /= Empty

        regionAccent =
            case theme.name of
                "Sewers" ->
                    if modBy 5 (p.x * 11 + p.y * 7) == 0 then
                        [ ov 5 18 3 9 "#2f6e3a" 0.75, ov 9 20 2 7 "#3d8546" 0.6 ]

                    else
                        []

                "Demon Halls" ->
                    if modBy 6 (p.x * 13 + p.y * 5) == 0 then
                        [ ov 11 11 2 14 "#ff6a2a" 0.7 ]

                    else
                        []

                _ ->
                    []
    in
    if showsFrontFace then
        -- 3/4 front masonry wall: dark recessed top cap + bright bevel rim + shaded brick face
        [ ov 0 0 cs 7 black 0.34
        , ov 0 7 cs 1.5 white 0.16
        , ov 0 14.5 cs 1.5 black 0.36
        , ov 0 21.5 cs 1.5 black 0.36
        , ov 0 (cs - 1.5) cs 1.5 black 0.45
        , ov 9 8.5 1.5 6 black 0.3
        , ov 21 8.5 1.5 6 black 0.3
        , ov 4 16 1.5 6 black 0.3
        , ov 16 16 1.5 6 black 0.3
        , ov 11 23 1.5 5 black 0.3
        ]
            ++ regionAccent

    else
        -- Wall-top roof block (recessed darker stone)
        [ ov 0 0 cs cs black 0.3
        , ov 0 0 cs 1 white 0.05
        , ov 0 13 cs 1 black 0.24
        , if modBy 2 (p.x + p.y) == 0 then
            ov 13 0 1 13 black 0.22

          else
            ov 7 14 1 14 black 0.22
        ]


fc : Float -> String
fc =
    String.fromFloat


ambientOverlay : Rogue.Render.Theme -> { x0 : Int, y0 : Int, x1 : Int, y1 : Int } -> Svg msg
ambientOverlay theme win =
    let
        color =
            case theme.name of
                "Sewers" ->
                    "#103024"

                "Prison" ->
                    "#2a1e0a"

                "Caves" ->
                    "#2a140a"

                "Halls" ->
                    "#190a2a"

                "Metropolis" ->
                    "#181820"

                _ ->
                    "#2a0808"
    in
    rect
        [ SA.x (px (win.x0 * cellSize))
        , SA.y (px (win.y0 * cellSize))
        , SA.width (px ((win.x1 - win.x0 + 1) * cellSize))
        , SA.height (px ((win.y1 - win.y0 + 1) * cellSize))
        , SA.fill color
        , HA.style "opacity" "0.10"
        , HA.style "pointer-events" "none"
        ]
        []


visibilityAt : Scene -> ( Int, Int ) -> Rogue.Render.Visibility
visibilityAt scene key =
    if Set.member key scene.visible then
        Rogue.Render.Visible

    else if Set.member key scene.explored then
        Rogue.Render.Remembered

    else
        Rogue.Render.Unseen


tileColor : Rogue.Render.Theme -> Tile -> Bool -> String
tileColor theme tile dim =
    let
        ( lit, faded ) =
            case tile of
                Wall ->
                    ( theme.wallLit, theme.wallDim )

                Floor ->
                    ( theme.floorLit, theme.floorDim )

                Door ->
                    ( theme.door, "#3c2a18" )

                OpenDoor ->
                    ( theme.floorLit, theme.floorDim )

                LockedDoor ->
                    ( "#c9a23a", "#5a4a1c" )

                SecretDoor ->
                    ( theme.wallLit, theme.wallDim )

                StairsDown ->
                    ( theme.floorLit, theme.floorDim )

                StairsUp ->
                    ( theme.floorLit, theme.floorDim )

                Chasm ->
                    ( "#140d20", "#0a0712" )

                Water ->
                    ( "#234e70", "#13293b" )

                Grass ->
                    ( "#2a572e", "#162e18" )

                Empty ->
                    ( "#05070c", "#05070c" )
    in
    if dim then
        faded

    else
        lit



-- GLYPHS & PIXEL ART -----------------------------------------------------------------------------


glyphSvg : Scene -> Glyph -> Maybe (Svg msg)
glyphSvg scene glyph =
    let
        key =
            ( glyph.pos.x, glyph.pos.y )

        seen =
            Set.member key scene.visible
    in
    if not seen then
        Nothing

    else if not scene.pixelArt then
        Just (textGlyph glyph)

    else
        case Sprite.resolve glyph.sprite glyph.char of
            Just spr ->
                let
                    ( tint, tintAlpha ) =
                        if glyph.tint == "" then
                            ( "", 0 )

                        else
                            ( glyph.tint, 0.38 )

                    isActor =
                        glyph.layer == Rogue.Render.layerActor || glyph.layer == Rogue.Render.layerHero

                    attrs =
                        HA.style "pointer-events" "none"
                            :: (if isActor then
                                    let
                                        delay =
                                            toFloat (modBy 9 (glyph.pos.x * 3 + glyph.pos.y * 5)) * 0.16
                                    in
                                    [ HA.style "animation" ("rg-bob 2.4s ease-in-out " ++ String.fromFloat delay ++ "s infinite") ]

                                else
                                    []
                               )

                    shadow =
                        if isActor then
                            [ rect
                                [ SA.x (fc (toFloat (glyph.pos.x * cellSize) + toFloat cellSize * 0.2))
                                , SA.y (fc (toFloat (glyph.pos.y * cellSize) + toFloat cellSize - 4.0))
                                , SA.width (fc (toFloat cellSize * 0.6))
                                , SA.height "3.5"
                                , SA.rx "1.75"
                                , SA.fill "#000000"
                                , HA.style "opacity" "0.4"
                                , HA.style "pointer-events" "none"
                                ]
                                []
                            ]

                        else
                            []
                in
                Just (g attrs (shadow ++ Sprite.toSvgColored cellSize glyph.pos glyph.color tint tintAlpha spr))

            Nothing ->
                Just (textGlyph glyph)


textGlyph : Glyph -> Svg msg
textGlyph glyph =
    text_
        [ SA.x (px (glyph.pos.x * cellSize + cellSize // 2))
        , SA.y (px (glyph.pos.y * cellSize + cellSize // 2))
        , SA.fill glyph.color
        , SA.fontSize (px (cellSize - 8))
        , SA.fontFamily "ui-monospace, Menlo, Consolas, monospace"
        , SA.textAnchor "middle"
        , SA.dominantBaseline "central"
        , HA.style "pointer-events" "none"
        ]
        [ Svg.text glyph.char ]



-- SPD-STYLE HUD ----------------------------------------------------------------------------------


hudView : Hud -> Html msg
hudView hud =
    let
        portraitSpr =
            Sprite.resolve
                (if hud.heroClass == "" then
                    "hero"

                 else
                    "hero-" ++ hud.heroClass
                )
                "@"

        xpPct =
            if hud.xpNext <= 0 then
                0

            else
                min 100 (hud.xp * 100 // hud.xpNext)
    in
    Html.div [ HA.class "rg-hud rg-panel" ]
        [ Html.div [ HA.class "rg-hero-header" ]
            [ Html.div [ HA.class "rg-portrait" ]
                [ case portraitSpr of
                    Just spr ->
                        Sprite.toStandaloneSvg 36 "" spr

                    Nothing ->
                        Html.text "@"
                ]
            , Html.div [ HA.style "flex" "1" ]
                [ Html.div [ HA.class "rg-depth-badge" ]
                    [ Html.text ("Depth " ++ String.fromInt hud.depth ++ " · " ++ hud.region) ]
                , Html.div [ HA.class "rg-hero-sub" ]
                    [ Html.text ("Lv." ++ String.fromInt hud.level ++ " · STR " ++ String.fromInt hud.str ++ " · " ++ String.fromInt hud.gold ++ "g") ]
                ]
            ]
        , hpBar hud
        , Html.div [ HA.class "rg-xp-wrap" ]
            [ Html.div [ HA.class "rg-xp-track" ]
                [ Html.div [ HA.class "rg-xp-fill", HA.style "width" (String.fromInt xpPct ++ "%") ] [] ]
            , Html.div [ HA.class "rg-xp-label" ]
                [ Html.span [] [ Html.text ("XP " ++ String.fromInt hud.xp ++ "/" ++ String.fromInt hud.xpNext) ]
                , Html.span [ HA.style "display" "flex", HA.style "gap" "4px" ]
                    [ Html.span [ HA.class "rg-statlabel" ] [ Html.text "Turn" ]
                    , Html.span [] [ Html.text (String.fromInt hud.turn) ]
                    ]
                ]
            ]
        , if hud.ability /= "" then
            abilityBar hud

          else
            Html.text ""
        , if hud.hunger /= "" then
            Html.div [ HA.class "rg-hunger-pill" ] [ Html.text ("🍖 " ++ hud.hunger) ]

          else
            Html.text ""
        , Html.div [ HA.class "rg-gear-box" ]
            [ statLine "Weapon" hud.weapon
            , statLine "Armour" hud.armour
            , if hud.ring /= "" then
                statLine "Ring" hud.ring

              else
                Html.text ""
            , if hud.keyring /= "" then
                statLine "Keys" hud.keyring

              else
                Html.text ""
            ]
        , if List.isEmpty hud.statuses then
            Html.text ""

          else
            Html.div [ HA.class "rg-status-chips" ]
                (List.map statusChip hud.statuses)
        , if hud.status /= "" then
            Html.div [ HA.class "rg-status-note" ] [ Html.text hud.status ]

          else
            Html.text ""
        , logView hud.log
        ]


abilityBar : Hud -> Html msg
abilityBar hud =
    let
        ready =
            hud.abilityPct >= 100
    in
    Html.div []
        [ Html.div [ HA.class "rg-statline", HA.style "font-size" "11.5px" ]
            [ Html.span [ HA.class "rg-statlabel" ] [ Html.text "Ability" ]
            , Html.span
                [ HA.style "color"
                    (if ready then
                        "#ffd166"

                     else
                        "#9aa7ba"
                    )
                , HA.style "font-weight"
                    (if ready then
                        "700"

                     else
                        "400"
                    )
                ]
                [ Html.text hud.ability ]
            ]
        , Html.div [ HA.class "rg-ability-track" ]
            [ Html.div
                [ HA.class
                    (if ready then
                        "rg-ability-fill is-ready"

                     else
                        "rg-ability-fill"
                    )
                , HA.style "width" (String.fromInt hud.abilityPct ++ "%")
                ]
                []
            ]
        ]


statusChip : String -> Html msg
statusChip label =
    let
        color =
            if String.startsWith "Poison" label then
                "#7fae5a"

            else if String.startsWith "Burn" label then
                "#ff7a3c"

            else if String.startsWith "Bleed" label then
                "#e0564b"

            else if String.startsWith "Regen" label || String.startsWith "Haste" label then
                "#5dd47a"

            else if String.startsWith "Light" label || String.startsWith "Invisible" label || String.startsWith "Levitating" label || String.startsWith "Shield" label then
                "#9be0ff"

            else if String.startsWith "Paralyz" label || String.startsWith "Slow" label || String.startsWith "Cripple" label then
                "#c9a0ff"

            else if String.startsWith "Weak" label || String.startsWith "Vulnerable" label then
                "#e0a83c"

            else
                "#9aa7ba"
    in
    Html.span [ HA.class "rg-status-chip", HA.style "color" color ] [ Html.text label ]


statLine : String -> String -> Html msg
statLine label value =
    Html.div [ HA.class "rg-statline" ]
        [ Html.span [ HA.class "rg-statlabel" ] [ Html.text label ]
        , Html.span [ HA.style "text-align" "right" ] [ Html.text value ]
        ]


hpBar : Hud -> Html msg
hpBar hud =
    let
        frac =
            if hud.maxHp <= 0 then
                0

            else
                toFloat (max 0 hud.hp) / toFloat hud.maxHp

        pct =
            String.fromInt (round (clamp 0 1 frac * 100)) ++ "%"

        shieldPct =
            if hud.maxHp <= 0 || hud.shield <= 0 then
                0

            else
                min 100 (hud.shield * 100 // hud.maxHp)

        color =
            if frac > 0.5 then
                "#5dd47a"

            else if frac > 0.25 then
                "#e0b341"

            else
                "#e0564b"

        hpText =
            String.fromInt (max 0 hud.hp)
                ++ " / "
                ++ String.fromInt hud.maxHp
                ++ (if hud.shield > 0 then
                        " (+" ++ String.fromInt hud.shield ++ ")"

                    else
                        ""
                   )
    in
    Html.div []
        [ statLine "HP" hpText
        , Html.div [ HA.class "rg-hpbar-track" ]
            [ Html.div
                [ HA.class "rg-hpbar-fill"
                , HA.style "width" pct
                , HA.style "background" color
                ]
                []
            , if shieldPct > 0 then
                Html.div
                    [ HA.class "rg-shield-fill"
                    , HA.style "width" (String.fromInt shieldPct ++ "%")
                    ]
                    []

              else
                Html.text ""
            ]
        ]


logView : List String -> Html msg
logView entries =
    Html.div [ HA.class "rg-log" ]
        (List.map (\e -> Html.div [ HA.class "rg-log-entry", HA.style "color" (logColor e) ] [ Html.text e ]) entries)


logColor : String -> String
logColor entry =
    let
        has s =
            String.contains s entry
    in
    if has "kill" || has "destroy" || has "level " || has "Victory" || has "recover" || has "find" || has "drops" || has "absorb" then
        "#8fd14f"

    else if has "die" || has "starving" || has "hits you" || has "shoots you" || has "scorches" || has "burns your" || has "bite" || has "succumb" then
        "#e0867a"

    else if has "drink" || has "read the scroll" || has "brew" || has "equip" || has "+" then
        "#e0c46a"

    else
        "#9aa7ba"


px : Int -> String
px n =
    String.fromInt n
