// The main entry point.
def main(): Unit \ IO = {
    run {
        Board.boardToList() |>
        Print.printBoard
    }
    with Print.runWithIO
    with Board.runWithStandard
}
