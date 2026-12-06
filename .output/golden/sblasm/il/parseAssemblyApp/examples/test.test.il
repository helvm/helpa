[ Instruction Nothing
    ( Just
        ( Directive
            ( Include "arch.inc.asq" )
        )
    )
, Instruction Nothing
    ( Just
        ( Directive
            ( Include "standard.asq" )
        )
    )
, Instruction Nothing
    ( Just
        ( Directive
            ( Include "io.asq" )
        )
    )
, Instruction Nothing
    ( Just
        ( Directive
            ( Include "test.asq" )
        )
    )
, Instruction Nothing
    ( Just
        ( Command "sble"
            [ Variable "z"
            , Variable "z"
            , Variable "main"
            ]
        )
    )
, Instruction Nothing
    ( Just
        ( Directive
            ( Macro "test_assert_eq" [] )
        )
    )
, Instruction Nothing
    ( Just
        ( Command "test::start"
            [ Variable "testName"
            , Variable "end"
            ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "sble"
            [ Variable "z"
            , Variable "z"
            , Variable "go"
            ]
        )
    )
, Instruction
    ( Just "a" )
    ( Just
        ( Directive
            ( Word
                ( Literal 5 :| [] )
            )
        )
    )
, Instruction
    ( Just "b" )
    ( Just
        ( Directive
            ( Word
                ( Literal 5 :| [] )
            )
        )
    )
, Instruction
    ( Just "go" )
    ( Just
        ( Command "test::assert_eq"
            [ Variable "a"
            , Variable "b"
            ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "jump"
            [ Variable "done" ]
        )
    )
, Instruction
    ( Just "testName" )
    ( Just
        ( Directive
            ( Asciiz "assert_eq" )
        )
    )
, Instruction
    ( Just "done" )
    ( Just
        ( Command "test::end" [] )
    )
, Instruction
    ( Just "end" ) Nothing
, Instruction Nothing
    ( Just ( Directive Endm ) )
, Instruction
    ( Just "main" )
    ( Just
        ( Command "test_assert_eq" [] )
    )
, Instruction Nothing
    ( Just
        ( Command "sble"
            [ Variable "z"
            , Variable "z"
            , Variable "HALT"
            ]
        )
    )
]