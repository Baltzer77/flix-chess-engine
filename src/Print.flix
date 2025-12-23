
pub eff Print {
    def printBoard(board: List[List[Tile]]): Unit
}

pub mod Print {
    pub def handle(f: a -> b \ ef): a -> b \ (ef - Print) + IO = x -> {
        run {
            f(x)
        }
        with handler Print {
            def printBoard(board, resume) = {
                println("Printing the board...");

                board |>
                List.forEach(
                    row -> {
                        row |>
                        List.foldLeft((acc, tile) -> acc + "${tile} ", "") |>
                        println
                    }
                );
                resume()
            }
        }
    }   

    pub def runWithIO(f: Unit -> b \ ef): b \ (ef - Print) + IO =
        handle(f)() 

}