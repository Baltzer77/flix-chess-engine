
pub enum Tile {
    case PieceTile(Piece)
    case EmptyTile
}

instance ToString[Tile] {
    pub def toString(t: Tile): String = match t {
        case Tile.PieceTile(p) => "${p}"
        case Tile.EmptyTile => "-"
    }
}

struct LocalBoard[r] {
    board: Array[Array[Tile, r], r],
    mut move: Int32
}

mod LocalBoard {
    pub def getMoveNumber(board: LocalBoard[r]): Int32 \ r = {
        board->move
    }


    pub def createBoard(rc: Region[r]): LocalBoard[r] \ r = {
        new LocalBoard @ rc {
            board = startPos(rc),
            move = 0
        }
    }

    pub def boardToList(board: LocalBoard[r]): List[List[Tile]] \ r = {
        board->board |>
        Array.toList |>
        List.map(row -> Array.toList(row))
    }

    def startPos(rc: Region[r]): Array[Array[Tile, r], r] \ r = {
        use Piece.Color;
        use Piece.Kind;
        Array#{
            Array#{
                Tile.PieceTile(Piece.Piece(Color.Black, Kind.Rook({hasMoved = false}))),
                Tile.PieceTile(Piece.Piece(Color.Black, Kind.Knight)),
                Tile.PieceTile(Piece.Piece(Color.Black, Kind.Bishop)),
                Tile.PieceTile(Piece.Piece(Color.Black, Kind.Queen)),
                Tile.PieceTile(Piece.Piece(Color.Black, Kind.King({hasMoved = false}))),
                Tile.PieceTile(Piece.Piece(Color.Black, Kind.Bishop)),
                Tile.PieceTile(Piece.Piece(Color.Black, Kind.Knight)),
                Tile.PieceTile(Piece.Piece(Color.Black, Kind.Rook({hasMoved = false})))
            } @ rc,
            Array.repeat(rc, 8, Tile.PieceTile(Piece.Piece(Color.Black, Kind.Pawn({hasMoved = false, movedTwo = 0})))),
            Array.repeat(rc, 8, Tile.EmptyTile),
            Array.repeat(rc, 8, Tile.EmptyTile),
            Array.repeat(rc, 8, Tile.EmptyTile),
            Array.repeat(rc, 8, Tile.EmptyTile),
            Array.repeat(rc, 8, Tile.PieceTile(Piece.Piece(Color.White, Kind.Pawn({hasMoved = false, movedTwo = 0})))),
            Array#{
                Tile.PieceTile(Piece.Piece(Color.White, Kind.Rook({hasMoved = false}))),
                Tile.PieceTile(Piece.Piece(Color.White, Kind.Knight)),
                Tile.PieceTile(Piece.Piece(Color.White, Kind.Bishop)),
                Tile.PieceTile(Piece.Piece(Color.White, Kind.Queen)),
                Tile.PieceTile(Piece.Piece(Color.White, Kind.King({hasMoved = false}))),
                Tile.PieceTile(Piece.Piece(Color.White, Kind.Bishop)),
                Tile.PieceTile(Piece.Piece(Color.White, Kind.Knight)),
                Tile.PieceTile(Piece.Piece(Color.White, Kind.Rook({hasMoved = false})))
            } @ rc
        } @ rc
    }

    pub def pieceAt(board: LocalBoard[r], pos: Position): Option[Piece] \ r = {
        if (not Board.onBoard(pos)) {
            None 
        }
        else {
            match  Array.get(pos#rank, board->board) |> Array.get(pos#file) {
                case Tile.PieceTile(p) => Some(p)
                case Tile.EmptyTile => None
            }   
        }
    }

    pub def setTile(board: LocalBoard[r], pos: Position, tile: Tile): Unit \ r = {
        Array.get(pos#rank, board->board) |>
        Array.put(tile, pos#file)
    }

    // assumes move is valid
    pub def applyMove(board: LocalBoard[r], move: MoveType, color: Piece.Color): Unit \ r = {
        ??? 
    }

    pub def undoMove(board: LocalBoard[r], move: MoveType, color: Piece.Color): Unit \ r = {
        ???
    }
}

pub eff Board {
    def pieceAt(pos: Position): Option[Piece]
    def getMoveNumber(): Int32
    def setTile(pos: Position, tile: Tile): Unit
    def applyMove(move: MoveType, color: Piece.Color): Unit
    def undoMove(move: MoveType, color: Piece.Color): Unit
    def boardToList(): List[List[Tile]]
}

pub mod Board {
    pub def onBoard(pos: Position): Bool = {
        pos#file >= 0 and pos#file < 8 and pos#rank >= 0 and pos#rank < 0
    }

    pub def handle(f: a -> b \ ef): a -> b \ (ef - Board) = x -> {
        region rc {
            let board = LocalBoard.createBoard(rc);
            run {
                f(x)
            }
            with handler Board {
                def pieceAt(pos, resume) = {
                    LocalBoard.pieceAt(board, pos) |> resume
                }
                def getMoveNumber(resume) = {
                    LocalBoard.getMoveNumber(board) |> resume
                }

                def setTile(pos, tile, resume) = {
                    LocalBoard.setTile(board, pos, tile) |> resume
                }

                def applyMove(move, color, resume) = {
                    LocalBoard.applyMove(board, move, color) |> resume  
                }

                def undoMove(move, color, resume) = {
                    LocalBoard.undoMove(board, move, color) |> resume
                }
                
                def boardToList(resume) = {
                    LocalBoard.boardToList(board) |> resume
                }
            }
        }
    }
    
    pub def runWithStandard(f: Unit -> b \ ef): b \ (ef - Board) =
        handle(f)()
}