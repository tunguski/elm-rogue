module Rogue.Tile exposing
    ( Tile(..)
    , isPassable
    , blocksSight
    , isStairs
    , glyph
    , name
    )

{-| The terrain of a single dungeon cell.

Tiles are deliberately a small closed set: the *content* that mods customise (enemies, items,
weapons) is data in `Rogue.Content`, but the terrain vocabulary is fixed so generation, field of
view and movement can pattern-match on it exhaustively.
-}


import Enum


type Tile
    = Wall
    | Floor
    | Door
    | OpenDoor
    | LockedDoor
    | SecretDoor
    | StairsDown
    | StairsUp
    | Chasm
    | Water
    | Grass
      -- An empty, never-generated cell (outside the level / unallocated).
    | Empty


type alias TileSpec =
    { passable : Bool
    , blocksSight : Bool
    , glyph : String
    , name : String
    }


tileEnum : Enum.Enum Tile
tileEnum =
    derive Enum.Enum Tile


tileTable : Enum.Table Tile TileSpec
tileTable =
    Enum.table tileEnum
        (\tile ->
            case tile of
                Wall ->
                    { passable = False, blocksSight = True, glyph = "#", name = "wall" }

                Floor ->
                    { passable = True, blocksSight = False, glyph = ".", name = "floor" }

                Door ->
                    -- Doors are treated as sight-blocking until stepped through; keeps rooms private.
                    { passable = True, blocksSight = True, glyph = "+", name = "door" }

                OpenDoor ->
                    { passable = True, blocksSight = False, glyph = "'", name = "open door" }

                LockedDoor ->
                    { passable = False, blocksSight = True, glyph = "+", name = "locked door" }

                SecretDoor ->
                    { passable = False, blocksSight = True, glyph = "#", name = "secret door" }

                StairsDown ->
                    { passable = True, blocksSight = False, glyph = ">", name = "stairs down" }

                StairsUp ->
                    { passable = True, blocksSight = False, glyph = "<", name = "stairs up" }

                Chasm ->
                    { passable = False, blocksSight = False, glyph = " ", name = "chasm" }

                Water ->
                    { passable = True, blocksSight = False, glyph = "~", name = "water" }

                Grass ->
                    -- Tall grass gives cover: it blocks line of sight until trampled to floor.
                    { passable = True, blocksSight = True, glyph = "\"", name = "tall grass" }

                Empty ->
                    { passable = False, blocksSight = True, glyph = " ", name = "void" }
        )


{-| Can a walking creature enter this cell? -}
isPassable : Tile -> Bool
isPassable tile =
    (Enum.get tileTable tile).passable


{-| Does this cell stop line of sight? (Closed doors and walls do; open floor does not.) -}
blocksSight : Tile -> Bool
blocksSight tile =
    (Enum.get tileTable tile).blocksSight


isStairs : Tile -> Bool
isStairs tile =
    tile == StairsDown || tile == StairsUp


{-| The default ASCII glyph for a tile (the ASCII renderer and tests use this; the SVG renderer
draws shapes instead). -}
glyph : Tile -> String
glyph tile =
    (Enum.get tileTable tile).glyph


name : Tile -> String
name tile =
    (Enum.get tileTable tile).name
