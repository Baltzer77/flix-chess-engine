pub eff BoardInput {
    def getInput(): Result[String,MoveType]
}

pub mod BoardInput {
    pub def handle(f: a -> b \ ef): a -> b \ (ef - BoardInput) + {Console, Board} = x -> {
        run {
            f(x)
        }
        with handler BoardInput {
            def getInput(resume) = {
                Console.println("Please enter your move:");

                let input = Console.readln();
                let move = Move.moveFromWeirdNotation(input);

                resume(move)
            }
        }
    }   

    pub def runWithIO(f: Unit -> b \ ef): b \ (ef - BoardInput) + {Console, Board} =
        handle(f)()
}