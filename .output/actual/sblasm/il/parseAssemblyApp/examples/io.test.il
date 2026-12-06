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
            ( Macro "test_printInt16" [] )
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
        ( Command "io::newline" [] )
    )
, Instruction Nothing
    ( Just
        ( Command "io::printStrNL"
            [ Variable "expect0" ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "io::printInt16"
            [ Variable "__sblasm_literal_0" ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "io::newline" [] )
    )
, Instruction Nothing
    ( Just
        ( Command "io::printStrNL"
            [ Variable "expect1" ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "io::printInt16"
            [ Variable "__sblasm_literal_1" ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "io::newline" [] )
    )
, Instruction Nothing
    ( Just
        ( Command "io::printStrNL"
            [ Variable "expect10" ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "io::printInt16"
            [ Variable "__sblasm_literal_10" ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "io::newline" [] )
    )
, Instruction Nothing
    ( Just
        ( Command "io::printStrNL"
            [ Variable "expect123" ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "io::printInt16"
            [ Variable "__sblasm_literal_123" ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "io::newline" [] )
    )
, Instruction Nothing
    ( Just
        ( Command "io::printStrNL"
            [ Variable "expectm123" ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "io::printInt16"
            [ Variable "__sblasm_literal_n123" ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "io::newline" [] )
    )
, Instruction Nothing
    ( Just
        ( Command "io::printStrNL"
            [ Variable "expect10201" ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "io::printInt16"
            [ Variable "__sblasm_literal_10201" ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "io::newline" [] )
    )
, Instruction Nothing
    ( Just
        ( Command "jump"
            [ Variable "end" ]
        )
    )
, Instruction
    ( Just "expect0" )
    ( Just
        ( Directive
            ( Asciiz "Should print 0" )
        )
    )
, Instruction
    ( Just "expect1" )
    ( Just
        ( Directive
            ( Asciiz "Should print 1" )
        )
    )
, Instruction
    ( Just "expect10" )
    ( Just
        ( Directive
            ( Asciiz "Should print 10" )
        )
    )
, Instruction
    ( Just "expect123" )
    ( Just
        ( Directive
            ( Asciiz "Should print 123" )
        )
    )
, Instruction
    ( Just "expectm123" )
    ( Just
        ( Directive
            ( Asciiz "Should print -123" )
        )
    )
, Instruction
    ( Just "expect10201" )
    ( Just
        ( Directive
            ( Asciiz "Should print 10201" )
        )
    )
, Instruction
    ( Just "testName" )
    ( Just
        ( Directive
            ( Asciiz "printInt16" )
        )
    )
, Instruction
    ( Just "end" ) Nothing
, Instruction Nothing
    ( Just ( Directive Endm ) )
, Instruction
    ( Just "main" )
    ( Just
        ( Command "test_printInt16" [] )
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