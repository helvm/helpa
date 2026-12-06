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
            ( Macro "test_add" [] )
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
        ( Command "add"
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
, Instruction
    ( Just "caseCount" )
    ( Just
        ( Directive
            ( Word
                ( Literal 4 :| [] )
            )
        )
    )
, Instruction
    ( Just "cases" )
    ( Just
        ( Directive
            ( Word
                ( Literal 5 :|
                    [ Literal 5
                    , Literal 10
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
                    ( -6 ) :|
                    [ Literal
                        ( -4 )
                    , Literal
                        ( -10 )
                    ]
                )
            )
        )
    )
, Instruction Nothing
    ( Just
        ( Directive
            ( Word
                ( Literal 0 :|
                    [ Literal 0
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
                    [ Literal 0
                    , Literal
                        ( -1 )
                    ]
                )
            )
        )
    )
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
            ( Asciiz "add" )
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
            ( Macro "test_inc" [] )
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
        ( Command "inc"
            [ Variable "a" ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "test::assert_eq"
            [ Variable "a"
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
                ( Literal 2 :| [] )
            )
        )
    )
, Instruction
    ( Just "caseCount" )
    ( Just
        ( Directive
            ( Word
                ( Literal 4 :| [] )
            )
        )
    )
, Instruction
    ( Just "cases" )
    ( Just
        ( Directive
            ( Word
                ( Literal 5 :|
                    [ Literal 6 ]
                )
            )
        )
    )
, Instruction Nothing
    ( Just
        ( Directive
            ( Word
                ( Literal 0 :|
                    [ Literal 1 ]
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
                    [ Literal 0 ]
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
                    [ Literal
                        ( -1 )
                    ]
                )
            )
        )
    )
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
            ( Asciiz "inc" )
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
            ( Macro "test_dec" [] )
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
        ( Command "dec"
            [ Variable "a" ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "test::assert_eq"
            [ Variable "a"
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
                ( Literal 2 :| [] )
            )
        )
    )
, Instruction
    ( Just "caseCount" )
    ( Just
        ( Directive
            ( Word
                ( Literal 4 :| [] )
            )
        )
    )
, Instruction
    ( Just "cases" )
    ( Just
        ( Directive
            ( Word
                ( Literal 5 :|
                    [ Literal 4 ]
                )
            )
        )
    )
, Instruction Nothing
    ( Just
        ( Directive
            ( Word
                ( Literal 0 :|
                    [ Literal
                        ( -1 )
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
                        ( -2 )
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
                    [ Literal
                        ( -3 )
                    ]
                )
            )
        )
    )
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
            ( Asciiz "dec" )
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
            ( Macro "test_neg" [] )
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
        ( Command "neg"
            [ Variable "a" ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "test::assert_eq"
            [ Variable "a"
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
                ( Literal 2 :| [] )
            )
        )
    )
, Instruction
    ( Just "caseCount" )
    ( Just
        ( Directive
            ( Word
                ( Literal 5 :| [] )
            )
        )
    )
, Instruction
    ( Just "cases" )
    ( Just
        ( Directive
            ( Word
                ( Literal 0 :|
                    [ Literal 0 ]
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
                    [ Literal 1 ]
                )
            )
        )
    )
, Instruction Nothing
    ( Just
        ( Directive
            ( Word
                ( Literal 1 :|
                    [ Literal
                        ( -1 )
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
                    [ Literal 2 ]
                )
            )
        )
    )
, Instruction Nothing
    ( Just
        ( Directive
            ( Word
                ( Literal 2 :|
                    [ Literal
                        ( -2 )
                    ]
                )
            )
        )
    )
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
            ( Asciiz "neg" )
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
            ( Macro "test_div" [] )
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
        ( Command "div"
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
, Instruction
    ( Just "caseCount" )
    ( Just
        ( Directive
            ( Word
                ( Literal 14 :| [] )
            )
        )
    )
, Instruction
    ( Just "cases" )
    ( Just
        ( Directive
            ( Word
                ( Literal 5 :|
                    [ Literal 15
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
                    [ Literal 14
                    , Literal 2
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
                    ( -3 ) :|
                    [ Literal 2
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
                ( Literal 7 :|
                    [ Literal
                        ( -3 )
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
                    [ Literal
                        ( -7 )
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
                    ( -6 ) :|
                    [ Literal
                        ( -2 )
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
                    ( -2 ) :|
                    [ Literal
                        ( -7 )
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
                ( Literal 2 :|
                    [ Literal
                        ( -6 )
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
                    ( -3 ) :|
                    [ Literal 7
                    , Literal
                        ( -2 )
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
                    ( -3 ) :|
                    [ Literal 6
                    , Literal
                        ( -2 )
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
                    [ Literal
                        ( -6 )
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
                    [ Literal 43
                    , Literal 8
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
                    ( -5 ) :|
                    [ Literal 43
                    , Literal
                        ( -8 )
                    ]
                )
            )
        )
    )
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
            ( Asciiz "div" )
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
            ( Macro "test_divMod" [] )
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
        ( Command "divMod"
            [ Variable "a"
            , Variable "b"
            , Variable "c"
            ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "test::assert_eq"
            [ Variable "b"
            , Variable "w1"
            ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "test::assert_eq"
            [ Variable "c"
            , Variable "w2"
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
                ( Literal 5 :| [] )
            )
        )
    )
, Instruction
    ( Just "caseCount" )
    ( Just
        ( Directive
            ( Word
                ( Literal 15 :| [] )
            )
        )
    )
, Instruction
    ( Just "cases" )
    ( Just
        ( Directive
            ( Word
                ( Literal 5 :|
                    [ Literal 15
                    , Literal 0
                    , Literal 3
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
                    [ Literal 14
                    , Literal 0
                    , Literal 2
                    , Literal 4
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
                    , Literal 0
                    , Literal 0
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
                    ( -3 ) :|
                    [ Literal 2
                    , Literal 0
                    , Literal 0
                    , Literal 2
                    ]
                )
            )
        )
    )
, Instruction Nothing
    ( Just
        ( Directive
            ( Word
                ( Literal 3 :|
                    [ Literal 2
                    , Literal 0
                    , Literal 0
                    , Literal 2
                    ]
                )
            )
        )
    )
, Instruction Nothing
    ( Just
        ( Directive
            ( Word
                ( Literal 7 :|
                    [ Literal
                        ( -3 )
                    , Literal 0
                    , Literal 0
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
                ( Literal 2 :|
                    [ Literal
                        ( -7 )
                    , Literal 0
                    , Literal
                        ( -3 )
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
                    ( -6 ) :|
                    [ Literal
                        ( -2 )
                    , Literal 0
                    , Literal 0
                    , Literal 2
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
                    [ Literal
                        ( -7 )
                    , Literal 0
                    , Literal 3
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
                ( Literal 2 :|
                    [ Literal
                        ( -6 )
                    , Literal 0
                    , Literal
                        ( -3 )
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
                    ( -3 ) :|
                    [ Literal 7
                    , Literal 0
                    , Literal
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
                ( Literal
                    ( -3 ) :|
                    [ Literal 6
                    , Literal 0
                    , Literal
                        ( -2 )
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
                    ( -2 ) :|
                    [ Literal
                        ( -6 )
                    , Literal 0
                    , Literal 3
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
                    [ Literal 43
                    , Literal 0
                    , Literal 8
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
                ( Literal
                    ( -5 ) :|
                    [ Literal 43
                    , Literal 0
                    , Literal
                        ( -8 )
                    , Literal 3
                    ]
                )
            )
        )
    )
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
    ( Just "c" )
    ( Just
        ( Directive
            ( Word
                ( Literal 0 :| [] )
            )
        )
    )
, Instruction
    ( Just "w1" )
    ( Just
        ( Directive
            ( Word
                ( Literal 0 :| [] )
            )
        )
    )
, Instruction
    ( Just "w2" )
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
            ( Asciiz "divMod" )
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
            ( Macro "test_mod" [] )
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
        ( Command "mod"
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
, Instruction
    ( Just "caseCount" )
    ( Just
        ( Directive
            ( Word
                ( Literal 16 :| [] )
            )
        )
    )
, Instruction
    ( Just "cases" )
    ( Just
        ( Directive
            ( Word
                ( Literal 5 :|
                    [ Literal 15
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
                    [ Literal 14
                    , Literal 4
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
                    ( -3 ) :|
                    [ Literal 2
                    , Literal 2
                    ]
                )
            )
        )
    )
, Instruction Nothing
    ( Just
        ( Directive
            ( Word
                ( Literal 3 :|
                    [ Literal 2
                    , Literal 2
                    ]
                )
            )
        )
    )
, Instruction Nothing
    ( Just
        ( Directive
            ( Word
                ( Literal 7 :|
                    [ Literal
                        ( -3 )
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
                ( Literal 2 :|
                    [ Literal
                        ( -7 )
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
                    ( -6 ) :|
                    [ Literal
                        ( -2 )
                    , Literal 2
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
                    [ Literal
                        ( -7 )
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
                ( Literal 2 :|
                    [ Literal
                        ( -6 )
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
                    ( -3 ) :|
                    [ Literal 7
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
                    ( -3 ) :|
                    [ Literal 6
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
                    ( -2 ) :|
                    [ Literal
                        ( -6 )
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
                    [ Literal 43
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
                ( Literal
                    ( -5 ) :|
                    [ Literal 43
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
                ( Literal 15 :|
                    [ Literal 1
                    , Literal 1
                    ]
                )
            )
        )
    )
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
            ( Asciiz "mod" )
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
            ( Macro "test_mul" [] )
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
        ( Command "mul"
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
, Instruction
    ( Just "caseCount" )
    ( Just
        ( Directive
            ( Word
                ( Literal 12 :| [] )
            )
        )
    )
, Instruction
    ( Just "cases" )
    ( Just
        ( Directive
            ( Word
                ( Literal 3 :|
                    [ Literal 2
                    , Literal 6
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
                    [ Literal 10
                    , Literal 50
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
                    [ Literal 15
                    , Literal 75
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
                    [ Literal 0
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
                ( Literal 0 :|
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
                    [ Literal 1
                    , Literal 5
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
                    [ Literal 5
                    , Literal 5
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
                    [ Literal 1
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
                ( Literal 2 :|
                    [ Literal 2
                    , Literal 4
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
                    [ Literal 3
                    , Literal
                        ( -6 )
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
                    [ Literal
                        ( -3 )
                    , Literal
                        ( -6 )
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
                    [ Literal
                        ( -3 )
                    , Literal 6
                    ]
                )
            )
        )
    )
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
            ( Asciiz "mul" )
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
            ( Macro "test_copy" [] )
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
        ( Command "copy"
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
, Instruction
    ( Just "caseCount" )
    ( Just
        ( Directive
            ( Word
                ( Literal 4 :| [] )
            )
        )
    )
, Instruction
    ( Just "cases" )
    ( Just
        ( Directive
            ( Word
                ( Literal 5 :|
                    [ Literal 5
                    , Literal 5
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
                    ( -6 ) :|
                    [ Literal
                        ( -6 )
                    , Literal
                        ( -6 )
                    ]
                )
            )
        )
    )
, Instruction Nothing
    ( Just
        ( Directive
            ( Word
                ( Literal 0 :|
                    [ Literal 0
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
                        ( -1 )
                    , Literal
                        ( -1 )
                    ]
                )
            )
        )
    )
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
            ( Asciiz "copy" )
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
        ( Command "test_add" [] )
    )
, Instruction Nothing
    ( Just
        ( Command "test_copy" [] )
    )
, Instruction Nothing
    ( Just
        ( Command "test_inc" [] )
    )
, Instruction Nothing
    ( Just
        ( Command "test_dec" [] )
    )
, Instruction Nothing
    ( Just
        ( Command "test_neg" [] )
    )
, Instruction Nothing
    ( Just
        ( Command "test_div" [] )
    )
, Instruction Nothing
    ( Just
        ( Command "test_divMod" [] )
    )
, Instruction Nothing
    ( Just
        ( Command "test_mod" [] )
    )
, Instruction Nothing
    ( Just
        ( Command "test_mul" [] )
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