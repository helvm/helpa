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
        ( Directive
            ( Macro "test_sble_sub" [] )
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
, Instruction
    ( Just "loop" )
    ( Just
        ( Command "sble"
            [ Variable "__sblasm_literal_0"
            , Variable "caseCount"
            , Variable "done"
            ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "dec"
            [ Variable "caseCount" ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "copyBlock_app"
            [ Variable "caseSize"
            , Variable "casePtr"
            , Variable "testVarPtr"
            ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "add"
            [ Variable "caseSize"
            , Variable "casePtr"
            ]
        )
    )
, Instruction
    ( Just "test" )
    ( Just
        ( Command "sble"
            [ Variable "a"
            , Variable "b"
            ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "test::assert_eq"
            [ Variable "b"
            , Variable "w"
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
    ( Just "caseSize" )
    ( Just
        ( Directive
            ( Word
                ( Literal 3 :| [] )
            )
        )
    )
, Instruction Nothing
    ( Just
        ( Directive
            ( Ifeq "arch::WORDSIZE" 16 )
        )
    )
, Instruction
    ( Just "caseCount" )
    ( Just
        ( Directive
            ( Word
                ( Literal 11 :| [] )
            )
        )
    )
, Instruction Nothing
    ( Just ( Directive Else ) )
, Instruction
    ( Just "caseCount" )
    ( Just
        ( Directive
            ( Word
                ( Literal 9 :| [] )
            )
        )
    )
, Instruction Nothing
    ( Just ( Directive Endif ) )
, Instruction
    ( Just "cases" )
    ( Just
        ( Directive
            ( Word
                ( Literal 5 :|
                    [ Literal 5
                    , Literal 0
                    ]
                )
            )
        )
    )
, Instruction Nothing
    ( Just
        ( Directive
            ( Word
                ( Literal
                    ( -1 ) :|
                    [ Literal
                        ( -4 )
                    , Literal
                        ( -3 )
                    ]
                )
            )
        )
    )
, Instruction Nothing
    ( Just
        ( Directive
            ( Word
                ( Literal
                    ( -2 ) :|
                    [ Literal 5
                    , Literal 7
                    ]
                )
            )
        )
    )
, Instruction Nothing
    ( Just
        ( Directive
            ( Word
                ( Literal 2 :|
                    [ Literal 5
                    , Literal 3
                    ]
                )
            )
        )
    )
, Instruction Nothing
    ( Just
        ( Directive
            ( Word
                ( Literal 5 :|
                    [ Literal
                        ( -2 )
                    , Literal
                        ( -7 )
                    ]
                )
            )
        )
    )
, Instruction Nothing
    ( Just
        ( Directive
            ( Word
                ( Literal 5 :|
                    [ Literal 2
                    , Literal
                        ( -3 )
                    ]
                )
            )
        )
    )
, Instruction Nothing
    ( Just
        ( Directive
            ( Word
                ( Literal
                    ( -1 ) :|
                    [ Literal 32766
                    , Literal 32767
                    ]
                )
            )
        )
    )
, Instruction Nothing
    ( Just
        ( Directive
            ( Word
                ( Literal
                    ( -1 ) :|
                    [ Literal 32767
                    , Literal 32768
                    ]
                )
            )
        )
    )
, Instruction Nothing
    ( Just
        ( Directive
            ( Word
                ( Literal
                    ( -1 ) :|
                    [ Literal 65534
                    , Literal 65535
                    ]
                )
            )
        )
    )
, Instruction Nothing
    ( Just
        ( Directive
            ( Ifeq "arch::WORDSIZE" 16 )
        )
    )
, Instruction Nothing
    ( Just
        ( Directive
            ( Word
                ( Literal
                    ( -1 ) :|
                    [ Literal 65535
                    , Literal 0
                    ]
                )
            )
        )
    )
, Instruction Nothing
    ( Just
        ( Directive
            ( Word
                ( Literal 1 :|
                    [ Literal 0
                    , Literal 65535
                    ]
                )
            )
        )
    )
, Instruction Nothing
    ( Just ( Directive Else ) )
, Instruction Nothing
    ( Just
        ( Directive
            ( Word
                ( Literal
                    ( -1 ) :|
                    [ Literal 65535
                    , Literal 65536
                    ]
                )
            )
        )
    )
, Instruction Nothing
    ( Just
        ( Directive
            ( Word
                ( Literal 1 :|
                    [ Literal 0
                    , Literal
                        ( -1 )
                    ]
                )
            )
        )
    )
, Instruction Nothing
    ( Just ( Directive Endif ) )
, Instruction
    ( Just "casePtr" )
    ( Just
        ( Directive
            ( Word
                ( Variable "cases" :| [] )
            )
        )
    )
, Instruction
    ( Just "testVarPtr" )
    ( Just
        ( Directive
            ( Word
                ( Variable "a" :| [] )
            )
        )
    )
, Instruction
    ( Just "a" )
    ( Just
        ( Directive
            ( Word
                ( Literal 0 :| [] )
            )
        )
    )
, Instruction
    ( Just "b" )
    ( Just
        ( Directive
            ( Word
                ( Literal 0 :| [] )
            )
        )
    )
, Instruction
    ( Just "w" )
    ( Just
        ( Directive
            ( Word
                ( Literal 0 :| [] )
            )
        )
    )
, Instruction
    ( Just "testName" )
    ( Just
        ( Directive
            ( Asciiz "sble_sub" )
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
, Instruction Nothing
    ( Just
        ( Directive
            ( Macro "test_sble_branch" [] )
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
, Instruction
    ( Just "loop" )
    ( Just
        ( Command "sble"
            [ Variable "__sblasm_literal_0"
            , Variable "caseCount"
            , Variable "done"
            ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "dec"
            [ Variable "caseCount" ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "copyBlock_app"
            [ Variable "caseSize"
            , Variable "casePtr"
            , Variable "testVarPtr"
            ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "add"
            [ Variable "caseSize"
            , Variable "casePtr"
            ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "sble"
            [ Variable "j"
            , Variable "j"
            ]
        )
    )
, Instruction
    ( Just "test" )
    ( Just
        ( Command "sble"
            [ Variable "a"
            , Variable "b"
            , Variable "le"
            ]
        )
    )
, Instruction
    ( Just "gt" )
    ( Just
        ( Command "sble"
            [ Variable "j"
            , Variable "j"
            , Variable "ass"
            ]
        )
    )
, Instruction
    ( Just "le" )
    ( Just
        ( Command "sble"
            [ Variable "__sblasm_literal_n1"
            , Variable "j"
            ]
        )
    )
, Instruction
    ( Just "ass" )
    ( Just
        ( Command "test::assert_eq"
            [ Variable "j"
            , Variable "w"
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
    ( Just "caseSize" )
    ( Just
        ( Directive
            ( Word
                ( Literal 3 :| [] )
            )
        )
    )
, Instruction Nothing
    ( Just
        ( Directive
            ( Ifeq "arch::WORDSIZE" 16 )
        )
    )
, Instruction
    ( Just "caseCount" )
    ( Just
        ( Directive
            ( Word
                ( Literal 11 :| [] )
            )
        )
    )
, Instruction Nothing
    ( Just ( Directive Else ) )
, Instruction
    ( Just "caseCount" )
    ( Just
        ( Directive
            ( Word
                ( Literal 7 :| [] )
            )
        )
    )
, Instruction Nothing
    ( Just ( Directive Endif ) )
, Instruction
    ( Just "cases" )
    ( Just
        ( Directive
            ( Word
                ( Literal 5 :|
                    [ Literal 5
                    , Literal 1
                    ]
                )
            )
        )
    )
, Instruction Nothing
    ( Just
        ( Directive
            ( Word
                ( Literal
                    ( -1 ) :|
                    [ Literal
                        ( -4 )
                    , Literal 1
                    ]
                )
            )
        )
    )
, Instruction Nothing
    ( Just
        ( Directive
            ( Word
                ( Literal
                    ( -2 ) :|
                    [ Literal 5
                    , Literal 0
                    ]
                )
            )
        )
    )
, Instruction Nothing
    ( Just
        ( Directive
            ( Word
                ( Literal 2 :|
                    [ Literal 5
                    , Literal 0
                    ]
                )
            )
        )
    )
, Instruction Nothing
    ( Just
        ( Directive
            ( Word
                ( Literal 5 :|
                    [ Literal
                        ( -2 )
                    , Literal 1
                    ]
                )
            )
        )
    )
, Instruction Nothing
    ( Just
        ( Directive
            ( Word
                ( Literal 5 :|
                    [ Literal 2
                    , Literal 1
                    ]
                )
            )
        )
    )
, Instruction Nothing
    ( Just
        ( Directive
            ( Word
                ( Literal
                    ( -1 ) :|
                    [ Literal 32766
                    , Literal 0
                    ]
                )
            )
        )
    )
, Instruction Nothing
    ( Just
        ( Directive
            ( Ifeq "arch::WORDSIZE" 16 )
        )
    )
, Instruction Nothing
    ( Just
        ( Directive
            ( Word
                ( Literal 1 :|
                    [ Literal
                        ( -32768 )
                    , Literal 0
                    ]
                )
            )
        )
    )
, Instruction Nothing
    ( Just
        ( Directive
            ( Word
                ( Literal
                    ( -1 ) :|
                    [ Literal 32767
                    , Literal 1
                    ]
                )
            )
        )
    )
, Instruction Nothing
    ( Just
        ( Directive
            ( Word
                ( Literal
                    ( -1 ) :|
                    [ Literal 65534
                    , Literal 1
                    ]
                )
            )
        )
    )
, Instruction Nothing
    ( Just
        ( Directive
            ( Word
                ( Literal
                    ( -1 ) :|
                    [ Literal 65535
                    , Literal 1
                    ]
                )
            )
        )
    )
, Instruction Nothing
    ( Just ( Directive Else ) )
, Instruction Nothing
    ( Just
        ( Directive
            ( Word
                ( Literal 1 :|
                    [ Literal
                        ( -32768 )
                    , Literal 1
                    ]
                )
            )
        )
    )
, Instruction Nothing
    ( Just
        ( Directive
            ( Word
                ( Literal
                    ( -1 ) :|
                    [ Literal 32767
                    , Literal 0
                    ]
                )
            )
        )
    )
, Instruction Nothing
    ( Just
        ( Directive
            ( Word
                ( Literal
                    ( -1 ) :|
                    [ Literal 65534
                    , Literal 0
                    ]
                )
            )
        )
    )
, Instruction Nothing
    ( Just
        ( Directive
            ( Word
                ( Literal
                    ( -1 ) :|
                    [ Literal 65535
                    , Literal 0
                    ]
                )
            )
        )
    )
, Instruction Nothing
    ( Just ( Directive Endif ) )
, Instruction
    ( Just "casePtr" )
    ( Just
        ( Directive
            ( Word
                ( Variable "cases" :| [] )
            )
        )
    )
, Instruction
    ( Just "testVarPtr" )
    ( Just
        ( Directive
            ( Word
                ( Variable "a" :| [] )
            )
        )
    )
, Instruction
    ( Just "a" )
    ( Just
        ( Directive
            ( Word
                ( Literal 0 :| [] )
            )
        )
    )
, Instruction
    ( Just "b" )
    ( Just
        ( Directive
            ( Word
                ( Literal 0 :| [] )
            )
        )
    )
, Instruction
    ( Just "w" )
    ( Just
        ( Directive
            ( Word
                ( Literal 0 :| [] )
            )
        )
    )
, Instruction
    ( Just "j" )
    ( Just
        ( Directive
            ( Word
                ( Literal 0 :| [] )
            )
        )
    )
, Instruction
    ( Just "testName" )
    ( Just
        ( Directive
            ( Asciiz "sble_branch" )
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
, Instruction Nothing
    ( Just
        ( Command "test_sble_sub" [] )
    )
, Instruction Nothing
    ( Just
        ( Command "test_sble_branch" [] )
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