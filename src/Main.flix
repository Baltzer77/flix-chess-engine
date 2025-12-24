// The main entry point.

def gameLoop(): Unit \ {Board, BoardInput, Print, Console} = {
    Board.boardToList() |>
    Print.printBoard;
    let move = BoardInput.getInput();
    match move {
        case Err(err) =>
            Console.println("Invalid move: ${err}")
        case Ok(mv) => 
            let boardValid = Move.validMove(mv);
            if (not boardValid) {
                Console.println("That move is not valid!");
                Console.println("List of valid moves:");
                Move.findAllMoves(Color.White) |>
                List.forEach(mv_ -> mv_ |> Move.notateMove |> Console.println)
            }
            else {
                Board.applyMove(mv)
            }
    };
    gameLoop()
    
}


def main(): Unit \ IO = {
    run {
        gameLoop()
    }
    with Print.runWithIO
    with BoardInput.runWithIO
    with Board.runWithStandard
    with Console.runWithIO
}
