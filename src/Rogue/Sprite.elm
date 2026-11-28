module Rogue.Sprite exposing
    ( Sprite
    , resolve
    , toSvg
    , toSvgColored
    , toStandaloneSvg
    , tileSprite
    )

{-| Original pixel-art sprite engine for the SVG renderer and UI portraits.

Sprites are 12×12 grids of palette-indexed characters rendered into horizontally run-merged SVG
`<rect>`s so node counts stay tiny. The special character `'@'` resolves to a caller-supplied
`accent` colour (e.g. a potion's per-run unidentified hue, a plant's bloom colour, or a well's
glow), so every potion, scroll, ring, wand, plant, and well is visually distinct.
-}

import Html exposing (Html)
import Html.Attributes as HA
import Rogue.Grid exposing (Pos)
import Svg exposing (Svg, rect, svg)
import Svg.Attributes as SA


type alias Sprite =
    { res : Int
    , rows : List String
    }


{-| The shared colour palette. `'@'` uses the dynamic `accent` colour; `.`/space are transparent. -}
palette : String -> Char -> String
palette accent c =
    case c of
        '@' ->
            if accent == "" then
                "#d04a3a"

            else
                accent

        'X' -> "#0a0c11"
        'k' -> "#161a22"
        'd' -> "#3a4150"
        'a' -> "#7a8498"
        'l' -> "#c2ccdc"
        'w' -> "#f1f5fb"
        's' -> "#aeb9cc"
        'i' -> "#5d6678"
        'r' -> "#d04a3a"
        'R' -> "#8c2c22"
        'o' -> "#e08a3c"
        'y' -> "#ecd24c"
        'G' -> "#d6b24c"
        'g' -> "#5cba57"
        'E' -> "#2f7a3a"
        'b' -> "#4f8bdc"
        'B' -> "#294a86"
        'c' -> "#5dd4cf"
        'p' -> "#a85ec8"
        'v' -> "#6a4ca0"
        'm' -> "#e07ab0"
        'n' -> "#9a6b3a"
        'N' -> "#5e3f22"
        'f' -> "#e7b487"
        't' -> "#b8884a"
        'h' -> "#6e4a2a"
        'e' -> "#caa86a"
        _ -> ""


{-| Pick the sprite for a glyph: exact semantic id wins, then item-family prefixes, then category char. -}
resolve : String -> String -> Maybe Sprite
resolve spriteId char =
    case sheet spriteId of
        Just s ->
            Just s

        Nothing ->
            if String.startsWith "seed-" spriteId then
                Just seedItem

            else if String.startsWith "potion-" spriteId then
                Just potion

            else if String.startsWith "scroll-" spriteId then
                Just scroll

            else if String.startsWith "wand-" spriteId then
                Just wand

            else if String.startsWith "ring-" spriteId then
                Just ring

            else
                sheet char


{-| Render a sprite at grid cell `pos` with no dynamic accent colour (backwards-compatible wrapper). -}
toSvg : Int -> Pos -> String -> Float -> Sprite -> List (Svg msg)
toSvg cell pos tint tintAlpha sprite =
    toSvgColored cell pos "" tint tintAlpha sprite


{-| Render a sprite at grid cell `pos`, substituting `accent` for `'@'` pixels and applying an
optional translucent `tint` wash. -}
toSvgColored : Int -> Pos -> String -> String -> Float -> Sprite -> List (Svg msg)
toSvgColored cell pos accent tint tintAlpha sprite =
    let
        pxf =
            toFloat cell / toFloat sprite.res

        ox =
            toFloat (pos.x * cell)

        oy =
            toFloat (pos.y * cell)

        rowSvg : Int -> String -> List (Svg msg)
        rowSvg y row =
            runs accent (String.toList row) 0 []
                |> List.map
                    (\run ->
                        rect
                            [ SA.x (ff (ox + toFloat run.start * pxf))
                            , SA.y (ff (oy + toFloat y * pxf))
                            , SA.width (ff (toFloat run.len * pxf + 0.5))
                            , SA.height (ff (pxf + 0.5))
                            , SA.fill run.color
                            , HA.style "shape-rendering" "crispEdges"
                            , HA.style "pointer-events" "none"
                            ]
                            []
                    )
    in
    List.concat (List.indexedMap rowSvg sprite.rows)
        ++ tintLayer cell pos tint tintAlpha


{-| Render a sprite as a standalone square SVG element (used for class cards and HUD hero portrait). -}
toStandaloneSvg : Int -> String -> Sprite -> Html msg
toStandaloneSvg size accent sprite =
    svg
        [ SA.width (String.fromInt size)
        , SA.height (String.fromInt size)
        , SA.viewBox ("0 0 " ++ String.fromInt size ++ " " ++ String.fromInt size)
        , HA.style "display" "block"
        ]
        (toSvgColored size { x = 0, y = 0 } accent "" 0 sprite)


tintLayer : Int -> Pos -> String -> Float -> List (Svg msg)
tintLayer cell pos tint tintAlpha =
    if tint == "" || tintAlpha <= 0 then
        []

    else
        [ rect
            [ SA.x (ff (toFloat (pos.x * cell)))
            , SA.y (ff (toFloat (pos.y * cell)))
            , SA.width (ff (toFloat cell))
            , SA.height (ff (toFloat cell))
            , SA.fill tint
            , HA.style "opacity" (ff tintAlpha)
            , HA.style "pointer-events" "none"
            ]
            []
        ]


type alias Run =
    { start : Int, len : Int, color : String }


runs : String -> List Char -> Int -> List Run -> List Run
runs accent chars idx acc =
    case chars of
        [] ->
            List.reverse acc

        c :: rest ->
            let
                col =
                    palette accent c
            in
            if col == "" then
                runs accent rest (idx + 1) acc

            else
                let
                    same =
                        takeWhileColor accent col rest

                    len =
                        1 + List.length same
                in
                runs accent (List.drop (List.length same) rest) (idx + len) ({ start = idx, len = len, color = col } :: acc)


takeWhileColor : String -> String -> List Char -> List Char
takeWhileColor accent col chars =
    case chars of
        [] ->
            []

        c :: rest ->
            if palette accent c == col then
                c :: takeWhileColor accent col rest

            else
                []


ff : Float -> String
ff =
    String.fromFloat



-- SHEET ------------------------------------------------------------------------------------------


sheet : String -> Maybe Sprite
sheet key =
    case key of
        -- Hero classes
        "@" -> Just hero
        "hero" -> Just hero
        "hero-warrior" -> Just heroWarrior
        "hero-mage" -> Just heroMage
        "hero-rogue" -> Just heroRogue
        "hero-huntress" -> Just heroHuntress
        "hero-duelist" -> Just heroDuelist

        -- Monsters
        "rat" -> Just rat
        "marsupial-rat" -> Just rat
        "snake" -> Just snake
        "gnoll-scout" -> Just gnoll
        "gnoll-archer" -> Just gnollArcher
        "gnoll-brute" -> Just gnollBrute
        "gnoll-shaman" -> Just shaman
        "gnoll-warlord" -> Just gnollWarlord
        "crab" -> Just crab
        "skeleton" -> Just skeleton
        "swarm" -> Just swarm
        "slime" -> Just slime
        "thief" -> Just thief
        "prison-guard" -> Just guard
        "cave-bat" -> Just bat
        "piranha" -> Just piranha
        "stone-golem" -> Just golem
        "spore-fungus" -> Just sporeFungus
        "ghoul" -> Just ghoul
        "fire-elemental" -> Just fireElemental
        "warlock" -> Just warlock
        "necromancer" -> Just necromancer
        "dwarf-monk" -> Just monk
        "demon" -> Just demon
        "succubus" -> Just succubus
        "ghost-ally" -> Just ghost
        "bee-ally" -> Just swarm
        "sheep" -> Just sheep
        "spider-queen" -> Just spiderQueen
        "dwarf-king" -> Just dwarfKing
        "yog-dzewa" -> Just yogDzewa

        -- Friendly NPCs
        "npc" -> Just npcSage
        "npc-ghost" -> Just ghost
        "npc-sage" -> Just npcSage
        "npc-wandmaker" -> Just npcWandmaker
        "npc-blacksmith" -> Just npcBlacksmith
        "npc-imp" -> Just npcImp

        -- Dungeon objects
        "chest" -> Just chest
        "crystal-chest" -> Just crystalChest
        "statue" -> Just statue
        "well" -> Just well
        "plant" -> Just plant
        "altar" -> Just altar
        "amulet" -> Just amulet
        "key" -> Just keyItem
        "iron-key" -> Just keyItem
        "crystal-key" -> Just keyItem
        "trap" -> Just trap

        -- Specific items
        "dew" -> Just dewdrop
        "bomb" -> Just bomb
        "ankh" -> Just ankh
        "torch" -> Just torch
        "spear" -> Just spear
        "glaive" -> Just spear
        "grim-glaive" -> Just spear
        "warhammer" -> Just hammer
        "mace" -> Just hammer
        "blazing-mace" -> Just hammer
        "dagger" -> Just dagger
        "vampiric-dagger" -> Just dagger
        "rapier" -> Just weapon
        "darts" -> Just darts
        "poison-darts" -> Just darts
        "fire-darts" -> Just darts
        "javelin" -> Just spear
        "shuriken" -> Just darts
        "boomerang" -> Just boomerang
        "honeypot" -> Just honeypot
        "mystery-meat" -> Just meat
        "cloak-of-shadows" -> Just cloak

        -- Item categories (keyed by glyph char)
        "!" -> Just potion
        "?" -> Just scroll
        "/" -> Just weapon
        "[" -> Just armour
        "=" -> Just ring
        "-" -> Just wand
        "%" -> Just food
        "$" -> Just gold
        "*" -> Just gem

        _ ->
            Nothing


tileSprite : String -> Maybe Sprite
tileSprite _ =
    Nothing



-- HEROES -----------------------------------------------------------------------------------------


hero : Sprite
hero =
    Sprite 12
        [ "............"
        , "...XXXX....."
        , "..XaaaaX...."
        , "..XfwfwX...."
        , "..XffffX...."
        , "...XffX....."
        , "..XEEEEX..Xs"
        , ".XEEEEEEXXs."
        , ".XbEEbEX.s.."
        , ".XEEEEEX...."
        , "..Xt..tX...."
        , "..XX..XX...."
        ]


heroWarrior : Sprite
heroWarrior =
    Sprite 12
        [ "....XrrX...."
        , "...XaaaaX..."
        , "..XaffffaX.."
        , "..XafwwfaX.."
        , "...XffffX..."
        , "...XiiiiX..."
        , "..XiiiiiiX.s"
        , ".XiisiisiXs."
        , ".XiiiiiiiXs."
        , "..XiiiiiX..."
        , "..Xd..dX...."
        , "..XX..XX...."
        ]


heroMage : Sprite
heroMage =
    Sprite 12
        [ "....XX......"
        , "...XvvX....c"
        , "..XvvvvX..c."
        , "..XffffX.cw."
        , "..XfwwfX.c.."
        , "...XffX.Xn.."
        , "..XvvvvXXn.."
        , ".XvvvvvvXn.."
        , ".XvbvvbvXn.."
        , ".XvvvvvvX..."
        , "..Xv..vX...."
        , "..XX..XX...."
        ]


heroRogue : Sprite
heroRogue =
    Sprite 12
        [ "...XXXX....."
        , "..XkkkkX...."
        , "..XkffkX...."
        , "..XfwwfX...."
        , "..XkffkX...."
        , "...XvvX....."
        , "..XvvvvX.s.."
        , ".XvvvvvvXs.."
        , ".XvvvvvvX..."
        , ".XvvvvvvX..."
        , "..Xv..vX...."
        , "..XX..XX...."
        ]


heroHuntress : Sprite
heroHuntress =
    Sprite 12
        [ "....XX...n.."
        , "...XhhX.XnX."
        , "..XhffhXnX.."
        , "..XfwwfXn..."
        , "...XffXXn..."
        , "...XffX.n..."
        , "..XEEEEXn..."
        , ".XEEEEEEn..."
        , ".XEgEEgEn..."
        , ".XEEEEEX...."
        , "..Xt..tX...."
        , "..XX..XX...."
        ]


heroDuelist : Sprite
heroDuelist =
    Sprite 12
        [ "............"
        , "...XhhhX...."
        , "..XhffhhX..."
        , "..XfwwffX..."
        , "...XffX....."
        , "..XttttX...s"
        , ".XttttttXXs."
        , ".XteeetXs..."
        , ".XttttttX..."
        , "..Xtt.tX...."
        , "..Xe..eX...."
        , "..XX..XX...."
        ]



-- MONSTERS ---------------------------------------------------------------------------------------


rat : Sprite
rat =
    Sprite 12
        [ "............"
        , "............"
        , "..X......X.."
        , ".XnX....XnX."
        , ".XnnXXXXnnX."
        , "XnnnnnnnnnnX"
        , "XnXwnnnwXnnX"
        , "XnnnnnnnnnnX"
        , ".XnnnnnnnnX."
        , "..XXnXXnXX.."
        , "....X..X...."
        , "....m..m...."
        ]


snake : Sprite
snake =
    Sprite 12
        [ "............"
        , "......XXX..."
        , ".....XEgEX.."
        , ".....XwEwX.."
        , "......XEEX.."
        , "....XXEEX..."
        , "...XEgEX...."
        , "..XEgEX....."
        , "..XEEX......"
        , "...XEgEX...."
        , "....XEgEX..."
        , ".....XXX...."
        ]


gnoll : Sprite
gnoll =
    Sprite 12
        [ "............"
        , "...X....X..."
        , "...XnX.XnX.."
        , "..XnnnXnnnX."
        , "..XnrXXrnX.."
        , "..XnnnnnnX.."
        , "...XnwwnX..."
        , "..XEEEEEEX.."
        , ".XEEnEEnEEX."
        , "..XEEEEEEX.."
        , "..Xt.XX.tX.."
        , "..XX....XX.."
        ]


gnollArcher : Sprite
gnollArcher =
    Sprite 12
        [ "...X...X..n."
        , "..XnX.XnXXn."
        , "..XnnnnnnXn."
        , "..XnyXXynXn."
        , "..XnnnnnnXn."
        , "..XttttttXn."
        , ".XttnttntXn."
        , "..XttttttXn."
        , "..XttXXttX.."
        , "..Xt....tX.."
        , "..XX....XX.."
        , "............"
        ]


gnollBrute : Sprite
gnollBrute =
    Sprite 12
        [ "...X....X..."
        , "..XnX..XnX.."
        , "..XnnXXnnX.."
        , ".XnnrXXrnnX."
        , ".XnnnnnnnnX."
        , ".XXnwwwwnXX."
        , "XRRREEEERRRX"
        , "XRREEEEEERRX"
        , ".XEEnnnnEEX."
        , ".XEEEEEEEEX."
        , ".Xtt.XX.ttX."
        , ".XX......XX."
        ]


gnollWarlord : Sprite
gnollWarlord =
    Sprite 12
        [ "..XGG..GGX.."
        , ".XnGGXXGGnX."
        , ".XnnrXXrnnX."
        , ".XnnnnnnnnX."
        , "XRRRwwwwRRRX"
        , "XRRRRRRRRRRX"
        , "XRRGGGGGGrrX"
        , ".XRRiiiiRRX."
        , ".XiiiiiiiiX."
        , ".Xtt.XX.ttX."
        , ".XX......XX."
        , "............"
        ]


shaman : Sprite
shaman =
    Sprite 12
        [ "............"
        , "....XXXX...."
        , "...XnnnnX..."
        , "...XnyynX..c"
        , "...XnwwnX.c."
        , "...XvvvvX.c."
        , "..XvvvvvvXc."
        , ".cXvccvvvX.."
        , ".XvvvvvvvvX."
        , "..XvvvvvvX.."
        , "...Xv..vX..."
        , "...XX..XX..."
        ]


crab : Sprite
crab =
    Sprite 12
        [ "............"
        , "............"
        , ".r........r."
        , "Xr.X.XX.X.rX"
        , ".XXrXXXXrXX."
        , "XrXroooorXrX"
        , "XrXowwwwoXrX"
        , ".XXooooooXX."
        , "..XoXXXXoX.."
        , "..XX....XX.."
        , "..X......X.."
        , ".XX......XX."
        ]


skeleton : Sprite
skeleton =
    Sprite 12
        [ "............"
        , "...XXXX....."
        , "..XllllX...."
        , "..XlXlXl...."
        , "..Xlllll...."
        , "...XllX....."
        , "..XlXlXlX..."
        , ".X.XlllX.X.."
        , "...XlXlX...."
        , "...Xl.lX...."
        , "..Xl..lX...."
        , "..XX..XX...."
        ]


swarm : Sprite
swarm =
    Sprite 12
        [ "...X........"
        , ".XkXk...Xk.."
        , "..Xk...XkXk."
        , "....XkX....."
        , ".Xk..k..Xk.."
        , "XkXk.XkX.k.."
        , "..k..XkXk..."
        , "...XkX...Xk."
        , ".Xk...Xk.kX."
        , "..XkXk..Xk.."
        , "...k..Xk...."
        , "......k....."
        ]


slime : Sprite
slime =
    Sprite 12
        [ "............"
        , "............"
        , "....XXXX...."
        , "..XEgggEX..."
        , ".XEgggggEX.."
        , ".XgwgggwgX.."
        , ".XgggggggX.."
        , ".XgXgggXgX.."
        , ".XEgggggEX.."
        , "..XEgEgEX..."
        , "...XX.XX...."
        , "............"
        ]


thief : Sprite
thief =
    Sprite 12
        [ "............"
        , "...XXXX....."
        , "..XvvvvX...."
        , "..XfyyfX...."
        , "..XffffX...."
        , "...XvvX....."
        , "..XvvvvX.G.."
        , ".XvvvvvvXG.."
        , ".XvBvvBvX..."
        , ".XvvvvvvX..."
        , "..Xv..vX...."
        , "..XX..XX...."
        ]


guard : Sprite
guard =
    Sprite 12
        [ "....XXXX...."
        , "...XaaaaX..s"
        , "...XaffaX.s."
        , "...XfwwfX.s."
        , "....XffX..s."
        , "...XiiiiX.s."
        , "..XiisiiiXs."
        , ".XiiisiiiX.."
        , ".XiiiiiiiX.."
        , "..XiiiiiX..."
        , "..Xd..dX...."
        , "..XX..XX...."
        ]


bat : Sprite
bat =
    Sprite 12
        [ "............"
        , "............"
        , ".X........X."
        , "XvX..XX..XvX"
        , "XvvXXvvXXvvX"
        , "XvvvvRRvvvvX"
        , ".XvvrwwrvvX."
        , "..XvvvvvvX.."
        , "...XvXXvX..."
        , "....XvvX...."
        , ".....XX....."
        , "............"
        ]


piranha : Sprite
piranha =
    Sprite 12
        [ "............"
        , "............"
        , "..XX........"
        , ".XbbX....X.."
        , "XbbbbXXXXbX."
        , "XbXwbbbbbbbX"
        , "XbbwbbbbbbX."
        , "XbbbrbbbbbX."
        , ".XbbbbbbbX.."
        , "..XbXXbX...."
        , "...X..X....."
        , "............"
        ]


golem : Sprite
golem =
    Sprite 12
        [ "...XXXXXX..."
        , "..XddddddX.."
        , "..XdaXXadX.."
        , "..XdaccaadX."
        , "..XddddddX.."
        , ".XddddddddX."
        , "XdaddddddaX."
        , "XddddddddddX"
        , ".XddddddddX."
        , ".Xdd.XX.ddX."
        , ".XddX..XddX."
        , ".XXX....XXX."
        ]


sporeFungus : Sprite
sporeFungus =
    Sprite 12
        [ "............"
        , "...XXXXXX..."
        , "..XppmmppX.."
        , ".XpmwppwmpX."
        , "XppppmmppppX"
        , "XppmmppmmppX"
        , ".XXXXXXXXXX."
        , "...XeeeeX..."
        , "...XeXXeX..."
        , "..XeeeeeeX.."
        , "..XeeeeeeX.."
        , "...XXXXXX..."
        ]


ghoul : Sprite
ghoul =
    Sprite 12
        [ "............"
        , "...XXXXX...."
        , "..XEEgEEX..."
        , "..XErErEX..."
        , "..XEglgEX..."
        , "...XEEEX...."
        , ".XXEgggEXX.."
        , "XgXEEgEEXgX."
        , ".X.XEEEX.X.."
        , "...XE.EX...."
        , "..XEE.EEX..."
        , "..XX...XX..."
        ]


fireElemental : Sprite
fireElemental =
    Sprite 12
        [ ".....yy....."
        , "....oyyo...."
        , "...ooyyoo..."
        , "..rrooyorr.."
        , "..rrywwyrr.."
        , ".rrooyyoorr."
        , ".rrooyyoorr."
        , "..rrooyorr.."
        , "..RrrrorrR.."
        , "...RrrrrR..."
        , "....RrrR...."
        , ".....RR....."
        ]


warlock : Sprite
warlock =
    Sprite 12
        [ "....XXXX...."
        , "...XvvvvX..."
        , "..XvkkkkvX.."
        , "..XkckkckX.."
        , "..XkkkkkkX.p"
        , "..XvvvvvvXp."
        , ".XvvvppvvXp."
        , ".XvvvvvvvXn."
        , ".XvvvvvvvXn."
        , "..Xvv..vvX.."
        , "..XX....XX.."
        , "............"
        ]


necromancer : Sprite
necromancer =
    Sprite 12
        [ "....XXXX...."
        , "...XkkkkX..."
        , "...XkXXkX..."
        , "...XllllX..."
        , "...XkwwkX..."
        , "..XppppppX.."
        , ".XpppppppX.G"
        , ".XppXppXpXG."
        , ".XpppppppX.."
        , ".XppppppppX."
        , "..Xp..pX...."
        , "..XX..XX...."
        ]


monk : Sprite
monk =
    Sprite 12
        [ "............"
        , "...XXXX....."
        , "..XffffX...."
        , "..XfwwfX...."
        , "..XffffX...."
        , "...XffX....."
        , "..XooooX...."
        , ".fXoooooXf.."
        , "fXXooooXXf.."
        , ".XoooooooX.."
        , "..Xo..oX...."
        , "..XX..XX...."
        ]


demon : Sprite
demon =
    Sprite 12
        [ "..X......X.."
        , ".XrX....XrX."
        , ".XrrXXXXrrX."
        , ".XrryXXyrrX."
        , ".XrrrrrrrrX."
        , "XRRrwwwwrRRX"
        , "XRRRRRRRRRRX"
        , "XRRRyRRyRRRX"
        , ".XRRRRRRRRX."
        , ".XRR.XX.RRX."
        , ".XXX....XXX."
        , "............"
        ]


succubus : Sprite
succubus =
    Sprite 12
        [ "............"
        , "...XXXX....."
        , "..XhhhhX...."
        , "..XmffmX...."
        , "..XfwwfX...."
        , "...XmmX....."
        , "X.XmmmmX.X.."
        , ".XmmmmmmXX.."
        , "..XmppmmX..."
        , "..XmmmmmX..."
        , "..Xm..mX...."
        , "..XX..XX...."
        ]


sheep : Sprite
sheep =
    Sprite 12
        [ "............"
        , "............"
        , "...wwww....."
        , "..wwwwww...."
        , ".wwXwwXww..."
        , ".kkwwwwkk..."
        , ".kfwwwwfk..."
        , "..wwwwwwf..."
        , "..wwwwww...."
        , "..k.ww.k...."
        , "..k.ww.k...."
        , "............"
        ]


ghost : Sprite
ghost =
    Sprite 12
        [ "............"
        , "....XXXX...."
        , "...XllllX..."
        , "..XlllllllX."
        , "..XlXllXllX."
        , "..XlllllllX."
        , "..XlllllllX."
        , "..XlllllllX."
        , "..XlllllllX."
        , "..XlXllXllX."
        , "..Xl.Xl.XlX."
        , "............"
        ]



-- FRIENDLY NPCS ----------------------------------------------------------------------------------


npcSage : Sprite
npcSage =
    Sprite 12
        [ "...XXXXX...."
        , "..XeeeeeX..."
        , "..Xefffee..."
        , "..XfwwffX..."
        , "..Xllllll..."
        , "..XbbbbbbX.."
        , ".XbbGbbGbbX."
        , ".XbbbbbbbbX."
        , ".XbbbbbbbbX."
        , "..Xbb..bbX.."
        , "..XX....XX.."
        , "............"
        ]


npcWandmaker : Sprite
npcWandmaker =
    Sprite 12
        [ "....XXX....."
        , "...XbbbX..c."
        , "..XbbbbbXcwc"
        , "..XfwwfXXc.."
        , "..XlllllXn.."
        , "..XBBBBBXXn."
        , ".XBBcBBcBXn."
        , ".XBBBBBBBX.."
        , ".XBBBBBBBX.."
        , "..XBB..BBX.."
        , "..XX....XX.."
        , "............"
        ]


npcBlacksmith : Sprite
npcBlacksmith =
    Sprite 12
        [ "...XXXXX...."
        , "..XhhhhhX..."
        , "..XhfffhX..."
        , "..XfwwffX..."
        , "..XhhhhhX.XX"
        , "..XnnnnnXXdd"
        , ".XnnNNnnXndd"
        , ".XnnnnnnXn.."
        , ".XnnnnnnX..."
        , "..Xd...dX..."
        , "..XX...XX..."
        , "............"
        ]


npcImp : Sprite
npcImp =
    Sprite 12
        [ "..X.....X..."
        , "..Xp...pX..."
        , "..XpppppX..."
        , "..XpyXypX..."
        , "..XpppppX..."
        , "...XpppX...."
        , "..XppGppX..."
        , ".XppGGGppX.."
        , "..XpppppX..."
        , "..Xp...pX..."
        , "..XX...XX..."
        , "............"
        ]



-- BOSSES -----------------------------------------------------------------------------------------


spiderQueen : Sprite
spiderQueen =
    Sprite 12
        [ "............"
        , "..X......X.."
        , ".XkX.XX.XkX."
        , "..XkXkkXkX.."
        , "X.XkkkkkkX.X"
        , ".XkrkkkrkX.."
        , ".XkkkkkkkkX."
        , "X.XkkkkkkX.X"
        , "..XkX..XkX.."
        , ".XkX.XX.XkX."
        , ".X........X."
        , "............"
        ]


dwarfKing : Sprite
dwarfKing =
    Sprite 12
        [ "...XGGGGX..."
        , "..XGyGyGX..."
        , "...XffffX..."
        , "...XfwwfX..."
        , "...XnffnX..."
        , "..XiiiiiiX.."
        , ".XiisssiiX.."
        , ".XiiGGGiiX.."
        , ".XiiiiiiiX.."
        , "..XiiiiiX..."
        , "..Xd...dX..."
        , "..XX...XX..."
        ]


yogDzewa : Sprite
yogDzewa =
    Sprite 12
        [ "..XppppppX.."
        , ".XpRppppRpX."
        , ".XpwppppwpX."
        , "XppppppppppX"
        , "XpRppwwppRpX"
        , "XppppwwppppX"
        , "XpRpppppppRX"
        , "XppppppppppX"
        , ".XppRppRppX."
        , ".XppppppppX."
        , "..XpX..XpX.."
        , "..X......X.."
        ]



-- OBJECTS ----------------------------------------------------------------------------------------


chest : Sprite
chest =
    Sprite 12
        [ "............"
        , "..XXXXXXXX.."
        , ".XnnnnnnnnX."
        , ".XnNNNNNNnX."
        , ".XnnnnnnnnX."
        , ".XXXXXXXXXX."
        , ".XnnnGGnnnX."
        , ".XnnGXXGnnX."
        , ".XnnGXXGnnX."
        , ".XnnnGGnnnX."
        , ".XnnnnnnnnX."
        , "..XXXXXXXX.."
        ]


crystalChest : Sprite
crystalChest =
    Sprite 12
        [ "............"
        , "..XXXXXXXX.."
        , ".XccccccccX."
        , ".XcwccccbcX."
        , ".XccccccccX."
        , ".XXXXXXXXXX."
        , ".XcccGGcccX."
        , ".XccGwwGccX."
        , ".XccGccGccX."
        , ".XcccGGcccX."
        , ".XcbccccbcX."
        , "..XXXXXXXX.."
        ]


statue : Sprite
statue =
    Sprite 12
        [ "....XXXX...."
        , "...XaaaaX..."
        , "...XaddaX..."
        , "...XaaaaX..."
        , "....XaaX...."
        , "...XaaaaX..."
        , "..XaaaaaaX.."
        , "..XaaaaaaX.."
        , "..XaaaaaaX.."
        , ".XddddddddX."
        , ".XddddddddX."
        , ".XXXXXXXXXX."
        ]


well : Sprite
well =
    Sprite 12
        [ "............"
        , "....X@@X...."
        , "...X@w@@X..."
        , "..XaaaaaaX.."
        , "..Xa@@@@aX.."
        , "..Xa@w@@aX.."
        , "..Xa@@@@aX.."
        , "..XddddddX.."
        , "...XddddX..."
        , "...XddddX..."
        , "..XddddddX.."
        , "..XXXXXXXX.."
        ]


plant : Sprite
plant =
    Sprite 12
        [ "............"
        , "....@@@@...."
        , "...@@ww@@..."
        , "...@@@@@@..."
        , "..g.@@@@.g.."
        , "...ggEggg..."
        , "....gEgg...."
        , "....gEg....."
        , "...XEEEEX..."
        , "...XEEEE...."
        , "....XXXX...."
        , "............"
        ]


altar : Sprite
altar =
    Sprite 12
        [ "............"
        , "....XwwX...."
        , "...XcwwcX..."
        , "..XaaaaaaX.."
        , "..XaaaaaaX.."
        , ".XddddddddX."
        , ".XnnnnnnnnX."
        , ".XddddddddX."
        , ".XnnnnnnnnX."
        , ".XddddddddX."
        , ".XnnnnnnnnX."
        , ".XXXXXXXXXX."
        ]


amulet : Sprite
amulet =
    Sprite 12
        [ "...X....X..."
        , "....X..X...."
        , ".....XX....."
        , "....XGGX...."
        , "...XGGGGX..."
        , "..XGGppGGX.."
        , "..XGpwppGX.."
        , "..XGppppGX.."
        , "..XGGppGGX.."
        , "...XGGGGX..."
        , "....XGGX...."
        , ".....XX....."
        ]


trap : Sprite
trap =
    Sprite 12
        [ "............"
        , "............"
        , "............"
        , ".a.a.a.a.a.."
        , "XaXaXaXaXaX."
        , "XddddddddddX"
        , "XddddddddddX"
        , ".XXXXXXXXXX."
        , "............"
        , "............"
        , "............"
        , "............"
        ]


keyItem : Sprite
keyItem =
    Sprite 12
        [ "............"
        , "...XGGGX...."
        , "..XGyyyGX..."
        , "..XGyXyGX..."
        , "..XGyyyGX..."
        , "...XGGGX...."
        , "....XGX....."
        , "....XGX....."
        , "....XGX....."
        , "....XGGX...."
        , "....XGXGX..."
        , "....XGGGX..."
        ]



-- ITEMS (recolorable '@' accents for distinct potions, scrolls, rings, wands, seeds!) ----------


potion : Sprite
potion =
    Sprite 12
        [ "............"
        , ".....XX....."
        , "....XnnX...."
        , ".....XX....."
        , "....X@@X...."
        , "...X@@@@X..."
        , "..X@w@@@@X.."
        , "..X@@@@@@X.."
        , "..X@w@@@@X.."
        , "..X@@@@@@X.."
        , "...X@@@@X..."
        , "....XXXX...."
        ]


scroll : Sprite
scroll =
    Sprite 12
        [ "............"
        , "..XXXXXXXX.."
        , ".XeeeeeeeeX."
        , ".Xe@ee@eeeX."
        , ".XeeeeeeeeX."
        , ".Xee@eee@eX."
        , ".XeeeeeeeeX."
        , ".Xeee@@eeeX."
        , ".Xeee@@eeeX."
        , ".XeeeeeeeeX."
        , "..XXXXXXXX.."
        , "....@..@...."
        ]


weapon : Sprite
weapon =
    Sprite 12
        [ "..........X."
        , ".........XsX"
        , "........XssX"
        , ".......XssX."
        , "......XssX.."
        , ".....XssX..."
        , "....XssX...."
        , "...XssX....."
        , ".G.XsX......"
        , "GnGXX......."
        , ".GnG........"
        , "..G........."
        ]


dagger : Sprite
dagger =
    Sprite 12
        [ "............"
        , "............"
        , "........X..."
        , ".......XsX.."
        , "......XssX.."
        , ".....XssX..."
        , "....XssX...."
        , "...XGsX....."
        , "..XGnX......"
        , "..XnX......."
        , "..XX........"
        , "............"
        ]


spear : Sprite
spear =
    Sprite 12
        [ ".........XX."
        , "........XssX"
        , ".......XsssX"
        , ".......XssX."
        , "......XnXX.."
        , ".....XnX...."
        , "....XnX....."
        , "...XnX......"
        , "..XnX......."
        , ".XnX........"
        , "XnX........."
        , "XX.........."
        ]


hammer : Sprite
hammer =
    Sprite 12
        [ ".....XXXX..."
        , "....XssssX.."
        , "....XsssssX."
        , "....XddddsX."
        , ".....XXddX.."
        , ".....XnXX..."
        , "....XnX....."
        , "...XnX......"
        , "..XnX......."
        , ".XnX........"
        , ".XX........."
        , "............"
        ]


darts : Sprite
darts =
    Sprite 12
        [ "............"
        , ".........X.."
        , "........XsX."
        , ".......XsX.."
        , "......XnX..."
        , ".....XnX...."
        , "....XnX....."
        , "...X@X......"
        , "..X@@X......"
        , "..XX........"
        , "............"
        , "............"
        ]


boomerang : Sprite
boomerang =
    Sprite 12
        [ "............"
        , "..XXXXX....."
        , ".XnnnnnXX..."
        , ".XnnGGnnnX.."
        , "..XXXXXnnX.."
        , "......XnnX.."
        , "......XnnX.."
        , ".....XnnX..."
        , "....XnnX...."
        , "....XXX....."
        , "............"
        , "............"
        ]


armour : Sprite
armour =
    Sprite 12
        [ "............"
        , "..XiXXiX...."
        , ".XiiiiiiX..."
        , "XiiiiiiiiX.."
        , "XiisssiiiX.."
        , "XiisiisiiX.."
        , "XiiiiiiiiX.."
        , ".XiiiiiiX..."
        , ".XiiiiiiX..."
        , "..XiiiiX...."
        , "..XiiiiX...."
        , "...XXXX....."
        ]


cloak : Sprite
cloak =
    Sprite 12
        [ "....XXXX...."
        , "...XvvvvX..."
        , "..XvkkkkvX.."
        , "..XvvvvvvX.."
        , ".XvvvvvvvvX."
        , ".XvvkkkkvvX."
        , ".XvvvvvvvvX."
        , ".XvvvvvvvvX."
        , "XvvvvvvvvvvX"
        , "XvvvXvvXvvvX"
        , ".XXX.XX.XXX."
        , "............"
        ]


ring : Sprite
ring =
    Sprite 12
        [ "............"
        , ".....@@....."
        , "....@XX@...."
        , "...XGGGGX..."
        , "..XGGXXGGX.."
        , "..XGX..XGX.."
        , "..XGX..XGX.."
        , "..XGGXXGGX.."
        , "...XGGGGX..."
        , "....XXXX...."
        , "............"
        , "............"
        ]


wand : Sprite
wand =
    Sprite 12
        [ "..........@."
        , ".........@w@"
        , "........@wX@"
        , ".......XwX@."
        , "......XnX..."
        , ".....XnX...."
        , "....XnX....."
        , "...XnX......"
        , "..XnX......."
        , ".XnX........"
        , "XGX........."
        , "GX.........."
        ]


seedItem : Sprite
seedItem =
    Sprite 12
        [ "............"
        , "............"
        , ".....XX....."
        , "....X@@X...."
        , "...X@w@@X..."
        , "...X@@@@X..."
        , "...X@@@@X..."
        , "....X@@X...."
        , ".....XX....."
        , "............"
        , "............"
        , "............"
        ]


dewdrop : Sprite
dewdrop =
    Sprite 12
        [ "............"
        , ".....X......"
        , "....XcX....."
        , "....XcX....."
        , "...Xcwcc...."
        , "...XcwcX...."
        , "..XcccccX..."
        , "..XcccccX..."
        , "...XcccX...."
        , "....XXX....."
        , "............"
        , "............"
        ]


honeypot : Sprite
honeypot =
    Sprite 12
        [ "............"
        , "...XXXXXX..."
        , "..XyyyyyyX.."
        , "...XooooX..."
        , "..XooooooX.."
        , "..XoGyyGoX.."
        , "..XooooooX.."
        , "..XooooooX.."
        , "...XooooX..."
        , "....XXXX...."
        , "............"
        , "............"
        ]


food : Sprite
food =
    Sprite 12
        [ "............"
        , "...XXXXXX..."
        , "..XnnnnnnX.."
        , ".XneeeeeenX."
        , ".XneeeeeenX."
        , ".XneeXeeenX."
        , ".XneeeeeenX."
        , ".XneeeXeenX."
        , ".XneeeeeenX."
        , "..XnnnnnnX.."
        , "...XXXXXX..."
        , "............"
        ]


meat : Sprite
meat =
    Sprite 12
        [ "............"
        , "............"
        , "...XXXXX...."
        , "..XrrrrrXX.."
        , ".XrrwrrrrrX."
        , ".XrrrrrrrrX."
        , "..Xrrrrrrll."
        , "...XXXXX.ll."
        , "............"
        , "............"
        , "............"
        , "............"
        ]


gem : Sprite
gem =
    Sprite 12
        [ "............"
        , ".....XX....."
        , "....X@@X...."
        , "...X@@@@X..."
        , "..X@w@@@@X.."
        , "..X@@@@@@X.."
        , "..X@@@@@@X.."
        , "...X@@@@X..."
        , "....X@@X...."
        , ".....XX....."
        , "............"
        , "............"
        ]


bomb : Sprite
bomb =
    Sprite 12
        [ ".......XX..."
        , "......Xy...."
        , ".....Xy....."
        , "....XXX....."
        , "..XkkkkX...."
        , ".XkkkkkkX..."
        , "XkkwkkkkkX.."
        , "XkkkkkkkkX.."
        , "XkkkkkkkkX.."
        , ".XkkkkkkX..."
        , "..XkkkkX...."
        , "....XX......"
        ]


ankh : Sprite
ankh =
    Sprite 12
        [ "...XccX....."
        , "..Xc..cX...."
        , "..Xc..cX...."
        , "...XccX....."
        , ".XcccccccX.."
        , "...XccX....."
        , "...XccX....."
        , "...XccX....."
        , "...XccX....."
        , "...XccX....."
        , "............"
        , "............"
        ]


torch : Sprite
torch =
    Sprite 12
        [ ".....o......"
        , "....ooo....."
        , "....oyo....."
        , "...oyyyo...."
        , "....ooo....."
        , ".....X......"
        , ".....n......"
        , ".....n......"
        , ".....n......"
        , ".....n......"
        , ".....n......"
        , "............"
        ]


gold : Sprite
gold =
    Sprite 12
        [ "............"
        , "............"
        , "...XX...XX.."
        , "..XGGX.XGGX."
        , "..XGyGXGyGX."
        , "..XGGGGGGGX."
        , ".XGGyGGGyGX."
        , ".XGGGGGGGGX."
        , ".XGyGGGyGGX."
        , ".XGGGGGGGGX."
        , "..XGGGGGGX.."
        , "...XXXXXX..."
        ]
