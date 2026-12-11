module LargeData exposing
    ( LargeData, set, get, decodeBytes, slice, width, migrate
    , store, stored, asset, keyFormat, afterSnapshot
    , evict
    )

{-| A value that a program keeps for a long time but seldom looks at, such as a picture or the body of an
HTTP response, kept where it costs little: once a snapshot of the program's state has saved it, it is a file
on the disk, and it is read back into memory only when `get` asks for it, and dropped from memory again when
memory is short.

`set` and `get` are all a program needs: `get (set x) == x`, and two `LargeData` are `==` exactly when
their values are. Saving is the business of the codecs that write the program's snapshots (`store`,
`stored`, `afterSnapshot`).

Where the files go is the directory `ECO_LARGE_DATA_DIR` names, and how much memory the saved values may
take, `ECO_LARGE_DATA_RAM`, in bytes (512 MiB if it is not set). Without a directory nothing is written and
every value stays in memory.


# Values

@docs LargeData, set, get, decodeBytes, slice, width, migrate


# For codecs

A program's snapshot codec saves a `LargeData` as the key `store` gives, and reads it back with `stored`.
A key names the format its file was written in (a number the codec chooses, such as the version of the
program's types), so that a codec that reads newer types can read an older file with a decoder for that
format followed by the migrations to its own type (`keyFormat`, `migrate`).
Once a snapshot of everything the program keeps is encoded, it calls `afterSnapshot`: the kernel cannot see
which values the program still has, so it drops the values that were not saved and that the snapshot did not
reach (unless they were made since the snapshot before). So every `LargeData` a program keeps must be in
what its snapshots encode; `get` of a dropped value stops the program.

@docs store, stored, asset, keyFormat, afterSnapshot


# Memory

@docs evict

-}

import Bytes exposing (Bytes)
import Bytes.Decode
import Eco.Kernel.LargeData


{-| A value of type `a`, kept by the LargeData kernel.
-}
type LargeData a
    = LargeData Int


{-| Keeps a value. Nothing is encoded or written now: that happens at the next snapshot that reaches it.
-}
set : a -> LargeData a
set value =
    LargeData (Eco.Kernel.LargeData.intern value)


{-| The value, read back from the disk if it was dropped from memory.
-}
get : LargeData a -> a
get (LargeData id) =
    Eco.Kernel.LargeData.get id


{-| Decodes kept Bytes.
-}
decodeBytes : Bytes.Decode.Decoder a -> LargeData Bytes -> Maybe a
decodeBytes decoder data =
    Bytes.Decode.decode decoder (get data)


{-| The bytes from `start` up to (not including) `end`, a negative one counted from the end, as `Array.slice`
has them. A saved value that isn't in memory stays on the disk: only these bytes are read, so a program can go
through a file far bigger than it would keep in memory.
-}
slice : Int -> Int -> LargeData Bytes -> Bytes
slice start end ((LargeData id) as data) =
    let
        total : Int
        total =
            width data

        place : Int -> Int
        place index =
            if index < 0 then
                max 0 (total + index)

            else
                min total index

        from : Int
        from =
            place start
    in
    sliceId from (max 0 (place end - from)) id


sliceId : Int -> Int -> Int -> Bytes
sliceId start length id =
    Eco.Kernel.LargeData.slice start length id


{-| How many bytes there are, without reading them from the disk.
-}
width : LargeData Bytes -> Int
width (LargeData id) =
    widthId id


widthId : Int -> Int
widthId id =
    Eco.Kernel.LargeData.width id


{-| A stored value passed on, unread, as a value of a migration's newer type: for a migration of a program's
saved types (a codec that reads the newer types reads its file with the migrations for the file's format, see
`stored`). It can't be read (`get` stops the program) until it has been saved and read back that way, so every
value is migrated by the same function, read or not. The value must be stored, as every value read from a
snapshot is.

-}
migrate : LargeData a -> LargeData b
migrate (LargeData id) =
    LargeData (migratedId id)


migratedId : Int -> Int
migratedId id =
    Eco.Kernel.LargeData.migrate id


{-| The key to save in place of the value: the first time, the value is encoded with `encode` and written
to the disk. `decoder` reads what `encode` writes; it reads the value back when it was dropped from memory.
`typeName` names the value's type (files of the same bytes are told apart by it) and `format` the format
`encode` writes; a key names the format of the file it names, which is an older one for a value that came
from an older file by `migrate`.
-}
store : String -> Int -> (a -> Bytes) -> Bytes.Decode.Decoder a -> LargeData a -> String
store typeName format encode decoder (LargeData id) =
    Eco.Kernel.LargeData.store typeName format encode (Bytes.Decode.decode decoder) id


{-| The format of the file a key names (`store`'s `format`), or `Nothing` for a key written by something
other than a codec, such as a program's host.
-}
keyFormat : String -> Maybe Int
keyFormat key =
    case String.split "@" key of
        [ _, format ] ->
            String.toInt format

        _ ->
            Nothing


{-| The value of the type named `typeName` saved under a key `store` gave, read lazily with `read`, which
reads the key's format; `current` says whether that is the format the codec itself writes (only then is the
value hash in the key used). `Nothing` when the file isn't there.
-}
stored : { typeName : String, current : Bool } -> (Bytes -> Maybe a) -> String -> Maybe (LargeData a)
stored how read key =
    let
        id =
            storedId how.typeName how.current read key
    in
    if id < 0 then
        Nothing

    else
        Just (LargeData id)


storedId : String -> Bool -> (Bytes -> Maybe a) -> String -> Int
storedId typeName current read key =
    Eco.Kernel.LargeData.stored typeName current read key


{-| A value the program was built with: the value of the type named `typeName` that its build stored under
`key` (as `store` gave it), in the build's assets ($ECO_LARGE_DATA_ASSETS) or, once a snapshot has reached it,
in the program's own files. Read lazily with `read`, like `stored`'s values. The program stops when the file
is in neither.
-}
asset : String -> (Bytes -> Maybe a) -> String -> LargeData a
asset typeName read key =
    LargeData (assetId typeName read key)


assetId : String -> (Bytes -> Maybe a) -> String -> Int
assetId typeName read key =
    Eco.Kernel.LargeData.asset typeName read key


{-| Drops saved values from memory, least recently used first, until those left take at most `bytes` (0
drops them all), and gives how many bytes it dropped; `get` reads them back from their files. For a program
told that the computer is short of memory: on its own the kernel only keeps them under `ECO_LARGE_DATA_RAM`.
Values not saved yet stay. The memory comes back once nothing else holds the values and the garbage collector
has run. The JavaScript kernel keeps every value, and gives 0.
-}
evict : Int -> Int
evict bytes =
    Eco.Kernel.LargeData.evict bytes


{-| To call once the snapshot `snapshot` is encoded: the files it needs (each the start of a key, before
the first `-`), and the values nothing saved or reached are dropped.
-}
afterSnapshot : Bytes -> List String
afterSnapshot snapshot =
    Eco.Kernel.LargeData.afterSnapshot snapshot
        |> String.lines
        |> List.filter (\line -> line /= "")
