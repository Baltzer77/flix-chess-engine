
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
    moves: MutList[MoveType, r],
    mut color: Color
}

mod LocalBoard {
    pub def createBoard(rc: Region[r]): LocalBoard[r] \ r = {
        new LocalBoard @ rc {
            board = startPos(rc),
            moves = MutList.empty(rc),
            color = Color.White
        }
    }

    pub def boardToList(board: LocalBoard[r]): List[List[Tile]] \ r = {
        board->board |>
        Array.toList |>
        List.map(row -> Array.toList(row))
    }

    def startPos(rc: Region[r]): Array[Array[Tile, r], r] \ r = {
        use Piece.Kind;
        Array#{
            Array#{
                Tile.PieceTile(Piece.Piece(Color.White, Kind.Rook, firstMove = -1)),
                Tile.PieceTile(Piece.Piece(Color.White, Kind.Knight, firstMove = -1)),
                Tile.PieceTile(Piece.Piece(Color.White, Kind.Bishop, firstMove = -1)),
                Tile.PieceTile(Piece.Piece(Color.White, Kind.Queen, firstMove = -1)),
                Tile.PieceTile(Piece.Piece(Color.White, Kind.King, firstMove = -1)),
                Tile.PieceTile(Piece.Piece(Color.White, Kind.Bishop, firstMove = -1)),
                Tile.PieceTile(Piece.Piece(Color.White, Kind.Knight, firstMove = -1)),
                Tile.PieceTile(Piece.Piece(Color.White, Kind.Rook, firstMove = -1))
            } @ rc,
            Array.repeat(rc, 8, Tile.PieceTile(Piece.Piece(Color.White, Kind.Pawn, firstMove = -1))),
            Array.repeat(rc, 8, Tile.EmptyTile),
            Array.repeat(rc, 8, Tile.EmptyTile),
            Array.repeat(rc, 8, Tile.EmptyTile),
            Array.repeat(rc, 8, Tile.EmptyTile),
            Array.repeat(rc, 8, Tile.PieceTile(Piece.Piece(Color.Black, Kind.Pawn, firstMove = -1))),
            Array#{
                Tile.PieceTile(Piece.Piece(Color.Black, Kind.Rook, firstMove = -1)),
                Tile.PieceTile(Piece.Piece(Color.Black, Kind.Knight, firstMove = -1)),
                Tile.PieceTile(Piece.Piece(Color.Black, Kind.Bishop, firstMove = -1)),
                Tile.PieceTile(Piece.Piece(Color.Black, Kind.Queen, firstMove = -1)),
                Tile.PieceTile(Piece.Piece(Color.Black, Kind.King, firstMove = -1)),
                Tile.PieceTile(Piece.Piece(Color.Black, Kind.Bishop, firstMove = -1)),
                Tile.PieceTile(Piece.Piece(Color.Black, Kind.Knight, firstMove = -1)),
                Tile.PieceTile(Piece.Piece(Color.Black, Kind.Rook, firstMove = -1))
            } @ rc
        } @ rc
    }

    pub def pieceAt(board: LocalBoard[r], pos: Position): Option[Piece] \ r = {
        if (not Board.onBoard(pos)) {
            None 
        }
        else {
            match Array.get(pos#rank, board->board) |> Array.get(pos#file) {
                case Tile.PieceTile(p) => Some(p)
                case Tile.EmptyTile => None
            }   
        }
    }

    def setTile(board: LocalBoard[r], pos: Position, tile: Tile): Unit \ r = {
        Array.get(pos#rank, board->board) |>
        Array.put(tile, pos#file)
    }

    def applySimpleMove(board: LocalBoard[r], move: Movement): Unit \ r = {
        let pieceOpt = pieceAt(board, move#prev);
        match pieceOpt {
            case Some(p) => {
                Piece.setFirstMove(p, getMoveNo(board)) |> Tile.PieceTile |>
                setTile(board, move#end);
                setTile(board, move#prev, Tile.EmptyTile)
            }
            case None => ()
        }
    }

    // assumes move is valid
    pub def applyMove(board: LocalBoard[r], move: MoveType): Unit \ r = {
        use Piece.Kind;
        use Piece.Piece;
        match move {
            case MoveType.Move(m) => 
                applySimpleMove(board, m)
            case MoveType.Capture(m, _) =>
                applySimpleMove(board, m)
            case MoveType.Promotion(m, k) =>
                let movement = Move.getMovement(m);
                match movement {
                    case Some(mv) =>
                        let pieceOpt = pieceAt(board, mv#prev);
                        match pieceOpt {
                            case Some(Piece(_, _, {firstMove})) => {
                                Piece.Piece(board->color, k, {firstMove = firstMove}) |>
                                Tile.PieceTile |>
                                setTile(board, mv#end);
                                setTile(board, mv#prev, Tile.EmptyTile)
                            }
                            case None => () // should not happen
                        }
                    case None => () // should not happen
                }
            case MoveType.Castle(_) => ??? // TODO
            case MoveType.EnPassant(m, capturePos) =>
                applySimpleMove(board, m);
                setTile(board, capturePos, Tile.EmptyTile)
        };
        MutList.push(move, board->moves);
        board->color = Color.opposite(board->color)
    }


    def undoSimpleMove(board: LocalBoard[r], move: Movement) : Unit \ r= {
        use Piece.Kind;
        use Piece.Piece;
        let pieceOpt = pieceAt(board, move#end);
        match pieceOpt {
            case Some(Piece(c, k, {firstMove = fm})) =>
                (if (fm == getMoveNo(board))
                    Piece(c, k, {firstMove = -1})
                else 
                    Piece(c, k, {firstMove = fm}))
                |> Tile.PieceTile |>
                setTile(board, move#prev);
                setTile(board, move#end, Tile.EmptyTile)
            case None => ()
        }
    }

    pub def undoMove(board: LocalBoard[r]): Unit \ r = {
        use Piece.Kind;
        use Piece.Piece;
        let move = MutList.pop(board->moves);
        match move {
            case Some(mv) => match mv {
                case MoveType.Move(m) =>
                    undoSimpleMove(board, m)
                case MoveType.Capture(m, capturedPiece) =>
                    undoSimpleMove(board, m);
                    Tile.PieceTile(capturedPiece) |>
                    setTile(board, m#end)
                case MoveType.Promotion(m, _) => {
                    
                    let endTile = match m {
                        case MoveType.Move(_) => // ugh pretty annoying that you can't shadow
                            Tile.EmptyTile
                        case MoveType.Capture(_, capturedPiece) =>
                            Tile.PieceTile(capturedPiece)
                        case _ => Tile.EmptyTile
                    }; 
                    match Move.getMovement(m) {
                        case Some(mv_) => 
                            let pieceOpt = pieceAt(board, mv_#end);
                            setTile(board, mv_#end, endTile);
                            match pieceOpt {
                                case Some(Piece(_, _, {firstMove = fm})) => 
                                    Piece.Piece(board->color, Kind.Pawn, {firstMove = fm}) |>
                                    Tile.PieceTile |>
                                    setTile(board, mv_#prev)
                                case None => () // should not happen
                            }
                        case None => ()
                    }
                }
                case MoveType.Castle(_) => ??? // TODO
                case MoveType.EnPassant(m, capturePos) => {
                    undoSimpleMove(board, m);
                    let capturedColor = Color.opposite(board->color);
                    Tile.PieceTile(Piece.Piece(capturedColor, Kind.Pawn, firstMove = getMoveNo(board) - 1)) |>
                    setTile(board, capturePos)
                }
            }
            
            case None => ()
        };
        board->color = Color.opposite(board->color)
    }

    pub def getPrevMove(board: LocalBoard[r]): Option[MoveType] \ r = {
        MutList.head(board->moves)
    }

    pub def getMoveNo(board: LocalBoard[r]): Int32 \ r = {
        MutList.length(board->moves)
    }
}

pub eff Board {
    def pieceAt(pos: Position): Option[Piece]
    def applyMove(move: MoveType): Unit
    def undoMove(): Unit
    def boardToList(): List[List[Tile]]
    def getPrevMove(): Option[MoveType]
    def getMoveNo(): Int32
}

pub mod Board {
    pub def onBoard(pos: Position): Bool = {
       (pos#file >= 0) and (pos#file < 8) and (pos#rank >= 0) and (pos#rank < 8)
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
                
                def applyMove(move, resume) = {
                    LocalBoard.applyMove(board, move) |> resume  
                }

                def undoMove(resume) = {
                    LocalBoard.undoMove(board) |> resume
                }
                
                def boardToList(resume) = {
                    LocalBoard.boardToList(board) |> resume
                }

                def getPrevMove(resume) = {
                    LocalBoard.getPrevMove(board) |> resume
                }

                def getMoveNo(resume) = {
                    LocalBoard.getMoveNo(board) |> resume
                }
            }
        }
    }
    
    pub def runWithStandard(f: Unit -> b \ ef): b \ (ef - Board) =
        handle(f)()
}