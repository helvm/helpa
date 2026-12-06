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
, Instruction Nothing
    ( Just
        ( Directive
            ( Ifdef "arch::VIC20" )
        )
    )
, Instruction
    ( Just "promptS" )
    ( Just
        ( Directive
            ( Ascii "ROCK, PAPER, SCISSORS" )
        )
    )
, Instruction Nothing
    ( Just
        ( Command "io::nl" [] )
    )
, Instruction Nothing
    ( Just
        ( Directive
            ( Ascii "R, P, S OR Q TO QUIT: " )
        )
    )
, Instruction Nothing
    ( Just
        ( Command "io::nlz" [] )
    )
, Instruction
    ( Just "userS" )
    ( Just
        ( Directive
            ( Asciiz "YOUR GUESS: " )
        )
    )
, Instruction
    ( Just "ourGuessS" )
    ( Just
        ( Command "io::nl" [] )
    )
, Instruction Nothing
    ( Just
        ( Directive
            ( Asciiz "COMPUTER GUESS: " )
        )
    )
, Instruction
    ( Just "invalidKeyS" ) Nothing
, Instruction Nothing
    ( Just
        ( Command "io::nl" [] )
    )
, Instruction Nothing
    ( Just
        ( Directive
            ( Ascii "INVALID KEY" )
        )
    )
, Instruction Nothing
    ( Just
        ( Command "io::nlz" [] )
    )
, Instruction
    ( Just "winS" )
    ( Just
        ( Directive
            ( Asciiz "COMPUTER WINS" )
        )
    )
, Instruction
    ( Just "loseS" )
    ( Just
        ( Directive
            ( Asciiz "YOU WIN" )
        )
    )
, Instruction
    ( Just "drawS" )
    ( Just
        ( Directive
            ( Asciiz "DRAW" )
        )
    )
, Instruction
    ( Just "score1S" )
    ( Just
        ( Directive
            ( Asciiz "SCORE - YOU: " )
        )
    )
, Instruction
    ( Just "score2S" )
    ( Just
        ( Command "io::nl" [] )
    )
, Instruction Nothing
    ( Just
        ( Directive
            ( Asciiz "   COMPUTER: " )
        )
    )
, Instruction Nothing
    ( Just ( Directive Else ) )
, Instruction
    ( Just "promptS" )
    ( Just
        ( Directive
            ( Asciiz "Rock, Paper, Scissors - Press r, p, s or q to quit: " )
        )
    )
, Instruction
    ( Just "userS" )
    ( Just
        ( Directive
            ( Asciiz "Your guess: " )
        )
    )
, Instruction
    ( Just "ourGuessS" )
    ( Just
        ( Directive
            ( Asciiz "  Computer guess: " )
        )
    )
, Instruction
    ( Just "invalidKeyS" ) Nothing
, Instruction Nothing
    ( Just
        ( Command "io::nl" [] )
    )
, Instruction Nothing
    ( Just
        ( Directive
            ( Ascii "Invalid key" )
        )
    )
, Instruction Nothing
    ( Just
        ( Command "io::nlz" [] )
    )
, Instruction
    ( Just "winS" )
    ( Just
        ( Directive
            ( Asciiz "Computer wins" )
        )
    )
, Instruction
    ( Just "loseS" )
    ( Just
        ( Directive
            ( Asciiz "You win" )
        )
    )
, Instruction
    ( Just "drawS" )
    ( Just
        ( Directive
            ( Asciiz "Draw" )
        )
    )
, Instruction
    ( Just "score1S" )
    ( Just
        ( Directive
            ( Asciiz "Score - You: " )
        )
    )
, Instruction
    ( Just "score2S" )
    ( Just
        ( Directive
            ( Asciiz "  Computer: " )
        )
    )
, Instruction Nothing
    ( Just ( Directive Endif ) )
, Instruction
    ( Just "outcome" )
    ( Just
        ( Directive
            ( Word
                ( Literal 0 :| [] )
            )
        )
    )
, Instruction
    ( Just "cdraw" )
    ( Just
        ( Directive
            ( Word
                ( Literal 0 :| [] )
            )
        )
    )
, Instruction
    ( Just "cwin" )
    ( Just
        ( Directive
            ( Word
                ( Literal 1 :| [] )
            )
        )
    )
, Instruction
    ( Just "close" )
    ( Just
        ( Directive
            ( Word
                ( Literal 2 :| [] )
            )
        )
    )
, Instruction
    ( Just "ptsUser" )
    ( Just
        ( Directive
            ( Word
                ( Literal 0 :| [] )
            )
        )
    )
, Instruction
    ( Just "ptsComp" )
    ( Just
        ( Directive
            ( Word
                ( Literal 0 :| [] )
            )
        )
    )
, Instruction
    ( Just "userGuess" )
    ( Just
        ( Directive
            ( Ascii " " )
        )
    )
, Instruction
    ( Just "userGuessC" )
    ( Just
        ( Directive
            ( Ascii " " )
        )
    )
, Instruction
    ( Just "userGuessP" )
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
    ( Just "rCh" )
    ( Just
        ( Directive
            ( Ascii "R" )
        )
    )
, Instruction
    ( Just "pCh" )
    ( Just
        ( Directive
            ( Ascii "P" )
        )
    )
, Instruction
    ( Just "sCh" )
    ( Just
        ( Directive
            ( Ascii "S" )
        )
    )
, Instruction
    ( Just "qCh" )
    ( Just
        ( Directive
            ( Ascii "Q" )
        )
    )
, Instruction
    ( Just "compGuess" )
    ( Just
        ( Directive
            ( Ascii "R" )
        )
    )
, Instruction
    ( Just "guessLn" )
    ( Just
        ( Directive
            ( Word
                ( Variable "guesses" :| [] )
            )
        )
    )
, Instruction
    ( Just "guessStart" )
    ( Just
        ( Directive
            ( Word
                ( Variable "guesses" :| [] )
            )
        )
    )
, Instruction
    ( Just "guesses" )
    ( Just
        ( Directive
            ( Ascii "RPS" )
        )
    )
, Instruction Nothing
    ( Just
        ( Directive
            ( Ascii "PSR" )
        )
    )
, Instruction Nothing
    ( Just
        ( Directive
            ( Ascii "RPS" )
        )
    )
, Instruction Nothing
    ( Just
        ( Directive
            ( Ascii "RPS" )
        )
    )
, Instruction Nothing
    ( Just
        ( Directive
            ( Ascii "PSR" )
        )
    )
, Instruction Nothing
    ( Just
        ( Directive
            ( Ascii "SRP" )
        )
    )
, Instruction Nothing
    ( Just
        ( Directive
            ( Word
                ( Literal 0 :| [] )
            )
        )
    )
, Instruction Nothing
    ( Just ( Directive Else ) )
, Instruction
    ( Just "rCh" )
    ( Just
        ( Directive
            ( Ascii "r" )
        )
    )
, Instruction
    ( Just "pCh" )
    ( Just
        ( Directive
            ( Ascii "p" )
        )
    )
, Instruction
    ( Just "sCh" )
    ( Just
        ( Directive
            ( Ascii "s" )
        )
    )
, Instruction
    ( Just "qCh" )
    ( Just
        ( Directive
            ( Ascii "q" )
        )
    )
, Instruction
    ( Just "compGuess" )
    ( Just
        ( Directive
            ( Ascii "r" )
        )
    )
, Instruction
    ( Just "guessLn" )
    ( Just
        ( Directive
            ( Word
                ( Variable "guesses" :| [] )
            )
        )
    )
, Instruction
    ( Just "guessStart" )
    ( Just
        ( Directive
            ( Word
                ( Variable "guesses" :| [] )
            )
        )
    )
, Instruction
    ( Just "guesses" )
    ( Just
        ( Directive
            ( Ascii "rps" )
        )
    )
, Instruction Nothing
    ( Just
        ( Directive
            ( Ascii "psr" )
        )
    )
, Instruction Nothing
    ( Just
        ( Directive
            ( Ascii "rps" )
        )
    )
, Instruction Nothing
    ( Just
        ( Directive
            ( Ascii "rps" )
        )
    )
, Instruction Nothing
    ( Just
        ( Directive
            ( Ascii "psr" )
        )
    )
, Instruction Nothing
    ( Just
        ( Directive
            ( Ascii "srp" )
        )
    )
, Instruction Nothing
    ( Just
        ( Directive
            ( Word
                ( Literal 0 :| [] )
            )
        )
    )
, Instruction Nothing
    ( Just ( Directive Endif ) )
, Instruction Nothing
    ( Just
        ( Directive
            ( Macro "guess" [ "guess" ] )
        )
    )
, Instruction Nothing
    ( Just
        ( Command "copy"
            [ Variable "guessLn"
            , Variable "isEnd+1"
            ]
        )
    )
, Instruction
    ( Just "isEnd" )
    ( Just
        ( Command "sble"
            [ Variable "z"
            , Literal 0
            , Variable "rstGuesses"
            ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "sble"
            [ Variable "z"
            , Variable "z"
            , Variable "getGuess"
            ]
        )
    )
, Instruction
    ( Just "rstGuesses" )
    ( Just
        ( Command "copy"
            [ Variable "guessStart"
            , Variable "guessLn"
            ]
        )
    )
, Instruction
    ( Just "getGuess" )
    ( Just
        ( Command "copy"
            [ Variable "guessLn"
            , Variable "guessLnC"
            ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "add"
            [ Variable "userGuessP"
            , Variable "guessLnC"
            ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "copy"
            [ Variable "guessLnC"
            , Variable "cpyWord+3"
            ]
        )
    )
, Instruction
    ( Just "cpyWord" )
    ( Just
        ( Command "sble"
            [ Variable "guess"
            , Variable "guess"
            ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "sble"
            [ Literal 0
            , Variable "z"
            ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "sble"
            [ Variable "z"
            , Variable "guess"
            ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "sble"
            [ Variable "__sblasm_literal_n3"
            , Variable "guessLn"
            ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "sble"
            [ Variable "z"
            , Variable "z"
            , Variable "done"
            ]
        )
    )
, Instruction
    ( Just "guessLnC" )
    ( Just
        ( Directive
            ( Word
                ( Literal 0 :| [] )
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
            ( Macro "if_eq"
                [ "a"
                , "b"
                , "addr"
                ]
            )
        )
    )
, Instruction Nothing
    ( Just
        ( Command "copy"
            [ Variable "b"
            , Variable "bC"
            ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "sble"
            [ Variable "a"
            , Variable "bC"
            ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "je"
            [ Variable "bC"
            , Variable "addr"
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
    ( Just "bC" )
    ( Just
        ( Directive
            ( Word
                ( Literal 0 :| [] )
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
            ( Macro "if_ne"
                [ "a"
                , "b"
                , "addr"
                ]
            )
        )
    )
, Instruction Nothing
    ( Just
        ( Command "copy"
            [ Variable "b"
            , Variable "bC"
            ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "sble"
            [ Variable "a"
            , Variable "bC"
            ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "jne"
            [ Variable "bC"
            , Variable "addr"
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
    ( Just "bC" )
    ( Just
        ( Directive
            ( Word
                ( Literal 0 :| [] )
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
            ( Macro "printScore" [] )
        )
    )
, Instruction Nothing
    ( Just
        ( Command "io::newline" [] )
    )
, Instruction Nothing
    ( Just
        ( Command "if_ne"
            [ Variable "outcome"
            , Variable "cwin"
            , Variable "tryLose"
            ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "io::printStr"
            [ Variable "winS" ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "jump"
            [ Variable "endResult" ]
        )
    )
, Instruction
    ( Just "tryLose" )
    ( Just
        ( Command "if_ne"
            [ Variable "outcome"
            , Variable "close"
            , Variable "elseDraw"
            ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "io::printStr"
            [ Variable "loseS" ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "jump"
            [ Variable "endResult" ]
        )
    )
, Instruction
    ( Just "elseDraw" )
    ( Just
        ( Command "io::printStr"
            [ Variable "drawS" ]
        )
    )
, Instruction
    ( Just "endResult" )
    ( Just
        ( Command "io::newline" [] )
    )
, Instruction Nothing
    ( Just
        ( Command "io::printStr"
            [ Variable "score1S" ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "io::printInt16"
            [ Variable "ptsUser" ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "io::printStr"
            [ Variable "score2S" ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "io::printInt16"
            [ Variable "ptsComp" ]
        )
    )
, Instruction Nothing
    ( Just ( Directive Endm ) )
, Instruction
    ( Just "main" ) Nothing
, Instruction
    ( Just "loop" )
    ( Just
        ( Command "guess"
            [ Variable "compGuess" ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "io::newline" [] )
    )
, Instruction Nothing
    ( Just
        ( Command "io::printStr"
            [ Variable "promptS" ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "sble"
            [ Variable "IN"
            , Variable "userGuess"
            ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "io::newline" [] )
    )
, Instruction Nothing
    ( Just
        ( Command "if_eq"
            [ Variable "qCh"
            , Variable "userGuess"
            , Variable "quit"
            ]
        )
    )
, Instruction
    ( Just "tryRock" )
    ( Just
        ( Command "if_ne"
            [ Variable "rCh"
            , Variable "userGuess"
            , Variable "tryPaper"
            ]
        )
    )
, Instruction
    ( Just "rock" )
    ( Just
        ( Command "sble"
            [ Variable "userGuessP"
            , Variable "userGuessP"
            ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "if_eq"
            [ Variable "rCh"
            , Variable "compGuess"
            , Variable "draw"
            ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "if_eq"
            [ Variable "pCh"
            , Variable "compGuess"
            , Variable "win"
            ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "jump"
            [ Variable "lose" ]
        )
    )
, Instruction
    ( Just "tryPaper" )
    ( Just
        ( Command "if_ne"
            [ Variable "pCh"
            , Variable "userGuess"
            , Variable "tryScissors"
            ]
        )
    )
, Instruction
    ( Just "paper" )
    ( Just
        ( Command "sble"
            [ Variable "userGuessP"
            , Variable "userGuessP"
            ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "sble"
            [ Variable "__sblasm_literal_n1"
            , Variable "userGuessP"
            ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "if_eq"
            [ Variable "rCh"
            , Variable "compGuess"
            , Variable "lose"
            ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "if_eq"
            [ Variable "pCh"
            , Variable "compGuess"
            , Variable "draw"
            ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "jump"
            [ Variable "win" ]
        )
    )
, Instruction
    ( Just "tryScissors" ) Nothing
, Instruction Nothing
    ( Just
        ( Command "if_ne"
            [ Variable "sCh"
            , Variable "userGuess"
            , Variable "invalidKey"
            ]
        )
    )
, Instruction
    ( Just "scissors" )
    ( Just
        ( Command "sble"
            [ Variable "userGuessP"
            , Variable "userGuessP"
            ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "sble"
            [ Variable "__sblasm_literal_n2"
            , Variable "userGuessP"
            ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "if_eq"
            [ Variable "rCh"
            , Variable "compGuess"
            , Variable "win"
            ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "if_eq"
            [ Variable "pCh"
            , Variable "compGuess"
            , Variable "lose"
            ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "jump"
            [ Variable "draw" ]
        )
    )
, Instruction
    ( Just "invalidKey" )
    ( Just
        ( Command "io::printStr"
            [ Variable "invalidKeyS" ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "jump"
            [ Variable "loop" ]
        )
    )
, Instruction
    ( Just "win" )
    ( Just
        ( Command "copy"
            [ Variable "cwin"
            , Variable "outcome"
            ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "inc"
            [ Variable "ptsComp" ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "jump"
            [ Variable "showResult" ]
        )
    )
, Instruction
    ( Just "draw" )
    ( Just
        ( Command "copy"
            [ Variable "cdraw"
            , Variable "outcome"
            ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "jump"
            [ Variable "showResult" ]
        )
    )
, Instruction
    ( Just "lose" )
    ( Just
        ( Command "copy"
            [ Variable "close"
            , Variable "outcome"
            ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "inc"
            [ Variable "ptsUser" ]
        )
    )
, Instruction
    ( Just "showResult" )
    ( Just
        ( Command "io::printStr"
            [ Variable "userS" ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "sble"
            [ Variable "userGuess"
            , Variable "OUT"
            ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "io::printStr"
            [ Variable "ourGuessS" ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "sble"
            [ Variable "compGuess"
            , Variable "OUT"
            ]
        )
    )
, Instruction Nothing
    ( Just
        ( Command "io::newline" [] )
    )
, Instruction Nothing
    ( Just
        ( Command "printScore" [] )
    )
, Instruction Nothing
    ( Just
        ( Command "io::newline" [] )
    )
, Instruction Nothing
    ( Just
        ( Command "jump"
            [ Variable "loop" ]
        )
    )
, Instruction
    ( Just "quit" )
    ( Just
        ( Command "sble"
            [ Variable "z"
            , Variable "z"
            , Variable "HALT"
            ]
        )
    )
]