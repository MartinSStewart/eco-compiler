module FloatNaNEqualityTest exposing (main)

{-| `==` finds NaN equal to NaN, so `x == x` holds for every value: on Floats directly, through a
variable, a polymorphic function and `(==)` as a function value, and nested in tuples, records,
lists, custom types, `Maybe`, `Dict` keys and values, `Set`, `SeqDict` and `Json.Value`s. A NaN is
still unequal to every number, and `/=` is the negation of `==`. `compare` already put NaN equal
to NaN (FloatIeeeSemanticsTest), so `Dict.get nan` finds a NaN key and `==` agrees with `compare`.
Elm on JavaScript uses `===`, so every NaN is unequal to itself there. The CHECK lines are eco's
results and the `-- ELM:` lines Elm's (elm/core 1.0.5 `_Utils_eqHelp`).
-}

-- DIVERGENCE: deliberate divergence from Elm (design_docs/float-semantics.md, CGEN_086): eco's == finds NaN equal to NaN, Elm's (JS ===) does not
-- CHECK: nan == nan: "True"
-- CHECK: nan /= nan: "False"
-- CHECK: nan == one: "False"
-- CHECK: nan /= one: "True"
-- CHECK: one == nan: "False"
-- CHECK: lit nan == 1: "False"
-- CHECK: neg nan == nan: "True"
-- CHECK: poly eq nan: "True"
-- CHECK: poly neq nan: "False"
-- CHECK: (==) map2: "True,False,True"
-- CHECK: tuple: "True"
-- CHECK: triple: "True"
-- CHECK: record: "True"
-- CHECK: record neq: "False"
-- CHECK: record vs one: "False"
-- CHECK: list: "True"
-- CHECK: list neq: "False"
-- CHECK: custom: "True"
-- CHECK: custom boxed: "True"
-- CHECK: maybe: "True"
-- CHECK: nested: "True"
-- CHECK: dict keys: "True"
-- CHECK: dict values: "True"
-- CHECK: dict get nan: "Just b"
-- CHECK: set: "True"
-- CHECK: seqdict: "True"
-- CHECK: seqdict get nan: "Just b"
-- CHECK: seqdict size: "2"
-- CHECK: compare nan nan: "EQ"
-- ELM: nan == nan: "False"
-- ELM: nan /= nan: "True"
-- ELM: nan == one: "False"
-- ELM: nan /= one: "True"
-- ELM: one == nan: "False"
-- ELM: lit nan == 1: "False"
-- ELM: neg nan == nan: "False"
-- ELM: poly eq nan: "False"
-- ELM: poly neq nan: "True"
-- ELM: (==) map2: "False,False,True"
-- ELM: tuple: "False"
-- ELM: triple: "False"
-- ELM: record: "False"
-- ELM: record neq: "True"
-- ELM: record vs one: "False"
-- ELM: list: "False"
-- ELM: list neq: "True"
-- ELM: custom: "False"
-- ELM: custom boxed: "False"
-- ELM: maybe: "False"
-- ELM: nested: "False"
-- ELM: dict keys: "False"
-- ELM: dict values: "False"
-- ELM: dict get nan: "Nothing"
-- ELM: set: "False"
-- ELM: seqdict: "False"
-- ELM: seqdict get nan: "Nothing"
-- ELM: seqdict size: "3"
-- ELM: compare nan nan: "GT"

import ConformanceHelp exposing (logAll, worker)
import Dict
import SeqDict
import Set


nan : Float
nan =
    0 / 0


one : Float
one =
    1


type Shape
    = Circle Float
    | Point Float Float


type Wrap a
    = Wrap a


poly : a -> a -> Bool
poly x y =
    x == y


polyNeq : a -> a -> Bool
polyNeq x y =
    x /= y


b : Bool -> String
b x =
    if x then
        "True"

    else
        "False"


str : Maybe String -> String
str m =
    case m of
        Just s ->
            "Just " ++ s

        Nothing ->
            "Nothing"


report : ()
report =
    logAll
        [ ( "nan == nan", b (nan == nan) )
        , ( "nan /= nan", b (nan /= nan) )
        , ( "nan == one", b (nan == one) )
        , ( "nan /= one", b (nan /= one) )
        , ( "one == nan", b (one == nan) )
        , ( "lit nan == 1", b (nan == 1) )
        , ( "neg nan == nan", b (negate nan == nan) )
        , ( "poly eq nan", b (poly nan nan) )
        , ( "poly neq nan", b (polyNeq nan nan) )
        , ( "(==) map2", String.join "," (List.map b (List.map2 (==) [ nan, nan, 1 ] [ nan, 1, 1 ])) )
        , ( "tuple", b (( nan, 1 ) == ( nan, 1 )) )
        , ( "triple", b (( 1, nan, "x" ) == ( 1, nan, "x" )) )
        , ( "record", b ({ x = nan, y = 2 } == { x = nan, y = 2 }) )
        , ( "record neq", b ({ x = nan, y = 2 } /= { x = nan, y = 2 }) )
        , ( "record vs one", b ({ x = nan, y = 2 } == { x = one, y = 2 }) )
        , ( "list", b ([ 1, nan, 3 ] == [ 1, nan, 3 ]) )
        , ( "list neq", b ([ 1, nan, 3 ] /= [ 1, nan, 3 ]) )
        , ( "custom", b (Point nan 1 == Point nan 1) )
        , ( "custom boxed", b (Wrap nan == Wrap nan) )
        , ( "maybe", b (Just nan == Just nan) )
        , ( "nested", b ([ { s = Circle nan, m = Just ( nan, [ nan ] ) } ] == [ { s = Circle nan, m = Just ( nan, [ nan ] ) } ]) )
        , ( "dict keys", b (Dict.fromList [ ( nan, "a" ), ( 1, "b" ) ] == Dict.fromList [ ( nan, "a" ), ( 1, "b" ) ]) )
        , ( "dict values", b (Dict.fromList [ ( 1, nan ) ] == Dict.fromList [ ( 1, nan ) ]) )
        , ( "dict get nan", str (Dict.get nan (Dict.fromList [ ( nan, "a" ), ( nan, "b" ), ( 1, "c" ) ])) )
        , ( "set", b (Set.fromList [ nan, 1 ] == Set.fromList [ 1, nan ]) )
        , ( "seqdict", b (SeqDict.fromList [ ( nan, "a" ), ( 1, "b" ) ] == SeqDict.fromList [ ( nan, "a" ), ( 1, "b" ) ]) )
        , ( "seqdict get nan", str (SeqDict.get nan (SeqDict.fromList [ ( nan, "a" ), ( nan, "b" ), ( 1, "c" ) ])) )
        , ( "seqdict size", String.fromInt (SeqDict.size (SeqDict.fromList [ ( nan, "a" ), ( negate nan, "b" ), ( 1, "c" ) ])) )
        , ( "compare nan nan", Debug.toString (compare nan nan) )
        ]


main : Program () () ()
main =
    worker report
