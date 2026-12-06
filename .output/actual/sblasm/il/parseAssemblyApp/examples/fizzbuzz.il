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
        ( Command "sble"
            [ Variable "z"
            , Variable "z"
            , Variable "main"
            ]
        )
    )
, Instruction
    ( Just "count" )
    ( Just
        ( Directive
            ( Word
                ( Literal 100 :| [] )
            )
        )
    )
, Instruction
    ( Just "n" )
    ( Just
        ( Directive
            ( Word
                ( Literal 1 :| [] )
            )
        )
    )
, Instruction
    ( Just "nC" )
    ( Just
        ( Directive
            ( Word
                ( Literal 0 :| [] )
            )
        )
    )
, Instruction Nothing
    ( Just
        ( Directive
            ( Ifdef "arch::VIC20" )
        )
    )
, Instruction
    ( Just "fizzbuzzS" )
    ( Just
        ( Directive
            ( Asciiz "FIZZBUZZ" )
        )
    )
, Instruction
    ( Just "fizzS" )
    ( Just
        ( Directive
            ( Asciiz "FIZZ" )
        )
    )
, Instruction
    ( Just "buzzS" )
    ( Just
        ( Directive
            ( Asciiz "BUZZ" )
        )
    )
, Instruction Nothing
    ( Just ( Directive Else ) )
, Instruction
    ( Just "fizzbuzzS" )
    ( Just
        ( Directive
            ( Asciiz "FizzBuzz" )
        )
    )
, Instruction
    ( Just "fizzS" )
    ( Just
        ( Directive
            ( Asciiz "Fizz" )
        )
    )
, Instruction
    ( Just "buzzS" )
    ( Just
        ( Directive
            ( Asciiz "Buzz" )
        )
    )
, Instruction Nothing
    ( Just ( Directive Endif ) )
, Instruction
    ( Just "spaceCh" )
    ( Just
        ( Directive
            ( Ascii " " )
        )
    )
, Instruction
    ( Just "main" )
    ( Just
        ( Command "inc"
            [ Variable "count" ]
        )
    )
, Instruction
    ( Just "loop" )
    ( Just
        ( Command "sble"
            [ Variable "__sblasm_literal_1"
            , Variable "count"
            , Variable "done"
            ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "copy"
            [ Variable "n"
            , Variable "nC"
            ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "mod"
            [ Variable "__sblasm_literal_15"
            , Variable "nC"
            ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "sble"
            [ Variable "z"
            , Variable "nC"
            , Variable "fizzbuzz"
            ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "copy"
            [ Variable "n"
            , Variable "nC"
            ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "mod"
            [ Variable "__sblasm_literal_3"
            , Variable "nC"
            ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "sble"
            [ Variable "z"
            , Variable "nC"
            , Variable "fizz"
            ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "copy"
            [ Variable "n"
            , Variable "nC"
            ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "mod"
            [ Variable "__sblasm_literal_5"
            , Variable "nC"
            ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "sble"
            [ Variable "z"
            , Variable "nC"
            , Variable "buzz"
            ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "io::printInt16"
            [ Variable "n" ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "jump"
            [ Variable "nextN" ]
        )
    )
, Instruction
    ( Just "fizzbuzz" )
    ( Just
        ( Command "io::printStr"
            [ Variable "fizzbuzzS" ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "jump"
            [ Variable "nextN" ]
        )
    )
, Instruction
    ( Just "fizz" )
    ( Just
        ( Command "io::printStr"
            [ Variable "fizzS" ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "jump"
            [ Variable "nextN" ]
        )
    )
, Instruction
    ( Just "buzz" )
    ( Just
        ( Command "io::printStr"
            [ Variable "buzzS" ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "jump"
            [ Variable "nextN" ]
        )
    )
, Instruction
    ( Just "nextN" )
    ( Just
        ( Command "inc"
            [ Variable "n" ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "sble"
            [ Variable "spaceCh"
            , Variable "OUT"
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
    ( Just "done" )
    ( Just
        ( Command "sble"
            [ Variable "z"
            , Variable "z"
            , Variable "HALT"
            ]
        )
    )
]