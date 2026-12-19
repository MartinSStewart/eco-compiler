module CompilerIssue2362NanTupleEqualityTest exposing (main)

{-| A tuple holding NaN equals itself and an equal copy, consistently.

<https://github.com/elm/compiler/issues/2362>

eco finds NaN equal to NaN (design_docs/float-semantics.md), so `p == q`, two separately built
`( NaN, 1 )` tuples, and `p == p`, one tuple compared with itself, are both True. Elm 0.19.1 returns
False for `p == q` but True for `p == p`, because its equality first checks whether both sides are
the same JavaScript object; the point of the issue is that the two must agree.

-}

-- CHECK: nan == nan: True
-- CHECK: p == q: True
-- CHECK: p == p: True

import Html exposing (text)


main =
    let
        nan =
            0 / 0

        p =
            ( nan, 1 )

        q =
            ( 0 / 0, 1 )

        _ =
            Debug.log "nan == nan" (nan == nan)

        _ =
            Debug.log "p == q" (p == q)

        _ =
            Debug.log "p == p" (p == p)
    in
    text "done"
