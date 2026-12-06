[ Instruction Nothing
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
, Instruction Nothing
    ( Just
        ( Directive
            ( Macro "jump" [ "addr" ] )
        )
    )
, Instruction Nothing
    ( Just
        ( Command "sble"
            [ Variable "z"
            , Variable "z"
            , Variable "addr"
            ]
        )
    )
, Instruction Nothing
    ( Just ( Directive Endm ) )
, Instruction Nothing
    ( Just
        ( Directive
            ( Macro "inc" [ "addr" ] )
        )
    )
, Instruction Nothing
    ( Just
        ( Command "sble"
            [ Variable "__sblasm_literal_n1"
            , Variable "addr"
            ]
        )
    )
, Instruction Nothing
    ( Just ( Directive Endm ) )
, Instruction Nothing
    ( Just
        ( Directive
            ( Macro "outputString" [ "str" ] )
        )
    )
, Instruction Nothing
    ( Just
        ( Command "sble"
            [ Variable "loop"
            , Variable "loop"
            ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "sble"
            [ Variable "checkEnd+1"
            , Variable "checkEnd+1"
            ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "sble"
            [ Variable "nAddr"
            , Variable "loop"
            ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "sble"
            [ Variable "nAddr"
            , Variable "checkEnd+1"
            ]
        )
    )
, Instruction
    ( Just "loop" )
    ( Just
        ( Command "sble"
            [ Variable "str"
            , Variable "OUT"
            ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "inc"
            [ Variable "loop" ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "inc"
            [ Variable "checkEnd+1" ]
        )
    )
, Instruction
    ( Just "checkEnd" )
    ( Just
        ( Command "sble"
            [ Variable "z"
            , Variable "str"
            , Variable "done"
            ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "jump"
            [ Variable "loop" ]
        )
    )
, Instruction
    ( Just "nAddr" )
    ( Just
        ( Directive
            ( Word
                ( Variable "0-(str)" :| [] )
            )
        )
    )
, Instruction
    ( Just "done" ) Nothing
, Instruction Nothing
    ( Just ( Directive Endm ) )
, Instruction Nothing
    ( Just
        ( Directive
            ( Macro "call" [ "addr" ] )
        )
    )
, Instruction Nothing
    ( Just
        ( Command "sble"
            [ Variable "ret"
            , Variable "addr+2"
            ]
        )
    )
, Instruction
    ( Just "jump" )
    ( Just
        ( Command "sble"
            [ Variable "z"
            , Variable "z"
            , Variable "addr+3"
            ]
        )
    )
, Instruction
    ( Just "ret" )
    ( Just
        ( Directive
            ( Word
                ( Variable "0-($+1)" :| [] )
            )
        )
    )
, Instruction Nothing
    ( Just ( Directive Endm ) )
, Instruction Nothing
    ( Just
        ( Directive
            ( Macro "retInst" [] )
        )
    )
, Instruction Nothing
    ( Just
        ( Command "sble"
            [ Variable "$+2"
            , Variable "$+1"
            , Literal 0
            ]
        )
    )
, Instruction Nothing
    ( Just ( Directive Endm ) )
, Instruction Nothing
    ( Just
        ( Command "sble"
            [ Variable "z"
            , Variable "z"
            , Variable "main"
            ]
        )
    )
, Instruction
    ( Just "helloWorld" )
    ( Just
        ( Command "retInst" [] )
    )
, Instruction Nothing
    ( Just
        ( Command "outputString"
            [ Variable "hello" ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "jump"
            [ Variable "helloWorld" ]
        )
    )
, Instruction
    ( Just "byeWorld" )
    ( Just
        ( Command "retInst" [] )
    )
, Instruction Nothing
    ( Just
        ( Command "outputString"
            [ Variable "bye" ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "jump"
            [ Variable "byeWorld" ]
        )
    )
, Instruction
    ( Just "hello" )
    ( Just
        ( Directive
            ( Asciiz "HELLO, WORLD!
            " )
        )
    )
, Instruction
    ( Just "bye" )
    ( Just
        ( Directive
            ( Asciiz "BYE, WORLD!
            " )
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
    ( Just "main" )
    ( Just
        ( Command "call"
            [ Variable "helloWorld" ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "call"
            [ Variable "byeWorld" ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "call"
            [ Variable "helloWorld" ]
        )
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