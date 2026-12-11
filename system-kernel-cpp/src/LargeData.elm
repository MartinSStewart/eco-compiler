module LargeData exposing
    ( LargeData, set, get, decodeBytes, migrate
    , store, stored, keyFormat, afterSnapshot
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

@docs LargeData, set, get, decodeBytes, migrate


# For codecs

A program's snapshot codec saves a `LargeData` as the key `store` gives, and reads it back with `stored`.
A key names the format its file was written in (a number the codec chooses, such as the version of the
program's types), so that a codec that reads newer types can read an older file with a decoder for that
format followed by the migration to its own type (`keyFormat`, `migrate`).
Once a snapshot of everything the program keeps is encoded, it calls `afterSnapshot`: the kernel cannot see
which values the program still has, so it drops the values that were not saved and that the snapshot did not
reach (unless they were made since the snapshot before). So every `LargeData` a program keeps must be in
what its snapshots encode; `get` of a dropped value stops the program.

@docs store, stored, keyFormat, afterSnapshot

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


{-| A value made from a kept one by `f`. When the kept value is stored and not needed now, nothing is read: the
new value shares the file, and `f` runs when `get` first asks for it. This is how a migration of a program's
types carries a `LargeData` over without reading every one.

A migrated value's value hash is learnt only when it is read, so until then `set` of an equal value gives
another `LargeData`, which isn't `==` to it.

-}
migrate : (a -> b) -> LargeData a -> LargeData b
migrate f (LargeData id) =
    let
        made =
            migratedId f id
    in
    if made < 0 then
        set (f (get (LargeData id)))

    else
        LargeData made


migratedId : (a -> b) -> Int -> Int
migratedId f id =
    Eco.Kernel.LargeData.migrate f id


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


{-| To call once the snapshot `snapshot` is encoded: the files it needs (each the start of a key, before
the first `-`), and the values nothing saved or reached are dropped.
-}
afterSnapshot : Bytes -> List String
afterSnapshot snapshot =
    Eco.Kernel.LargeData.afterSnapshot snapshot
        |> String.lines
        |> List.filter (\line -> line /= "")
