module LargeData exposing
    ( LargeData, set, get, decodeBytes
    , store, stored, afterSnapshot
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

@docs LargeData, set, get, decodeBytes


# For codecs

A program's snapshot codec saves a `LargeData` as the key `store` gives, and reads it back with `stored`.
Once a snapshot of everything the program keeps is encoded, it calls `afterSnapshot`: the kernel cannot see
which values the program still has, so it drops the values that were not saved and that the snapshot did not
reach (unless they were made since the snapshot before). So every `LargeData` a program keeps must be in
what its snapshots encode; `get` of a dropped value stops the program.

@docs store, stored, afterSnapshot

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


{-| The key to save in place of the value: the first time, the value is encoded with `encode` and written
to the disk. `decoder` reads what `encode` writes; it reads the value back when it was dropped from memory.
-}
store : (a -> Bytes) -> Bytes.Decode.Decoder a -> LargeData a -> String
store encode decoder (LargeData id) =
    Eco.Kernel.LargeData.store encode (Bytes.Decode.decode decoder) id


{-| The value saved under a key `store` gave, read lazily with `decoder`; or `Nothing` when its file isn't
there.
-}
stored : Bytes.Decode.Decoder a -> String -> Maybe (LargeData a)
stored decoder key =
    let
        id =
            storedId decoder key
    in
    if id < 0 then
        Nothing

    else
        Just (LargeData id)


storedId : Bytes.Decode.Decoder a -> String -> Int
storedId decoder key =
    Eco.Kernel.LargeData.stored (Bytes.Decode.decode decoder) key


{-| To call once the snapshot `snapshot` is encoded: the files it needs (each the start of a key, before
the first `-`), and the values nothing saved or reached are dropped.
-}
afterSnapshot : Bytes -> List String
afterSnapshot snapshot =
    Eco.Kernel.LargeData.afterSnapshot snapshot
        |> String.lines
        |> List.filter (\line -> line /= "")
