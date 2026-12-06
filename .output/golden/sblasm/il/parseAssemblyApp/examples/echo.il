[ Instruction Nothing
    ( Just
        ( Directive
            ( Equ "IN"
                ( -1 )
            )
        )
    )
, Instruction Nothing
    ( Just
        ( Directive
            ( Equ "OUT"
                ( -1 )
            )
        )
    )
, Instruction Nothing
    ( Just
        ( Directive
            ( Equ "HALT"
                ( -1 )
            )
        )
    )
, Instruction
    ( Just "loop" )
    ( Just
        ( Command "sble"
            [ Variable "IN"
            , Variable "ch"
            ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "sble"
            [ Variable "chC"
            , Variable "chC"
            ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "sble"
            [ Variable "ch"
            , Variable "z"
            ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "sble"
            [ Variable "z"
            , Variable "chC"
            ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "sble"
            [ Variable "bell"
            , Variable "chC"
            , Variable "HALT"
            ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "sble"
            [ Variable "ch"
            , Variable "OUT"
            ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "sble"
            [ Variable "z"
            , Variable "z"
            , Variable "loop"
            ]
        )
    )
, Instruction
    ( Just "z" )
    ( Just
        ( Directive
            ( Word
                ( Literal 0 :| [] )
            )
        )
    )
, Instruction
    ( Just "bell" )
    ( Just
        ( Directive
            ( Word
                ( Literal 7 :| [] )
            )
        )
    )
, Instruction
    ( Just "ch" )
    ( Just
        ( Directive
            ( Word
                ( Literal 0 :| [] )
            )
        )
    )
, Instruction
    ( Just "chC" )
    ( Just
        ( Directive
            ( Word
                ( Literal 0 :| [] )
            )
        )
    )
]