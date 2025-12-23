pub type alias Position = {
    file = Int32, // 0-7 for a-h
    rank = Int32  // 0-7 for 1-8
}

pub type alias Movement = {
    prev = Position,
    end = Position
}

// file dir represents change in file (a-h) not moving up and down the file
// rank dir represents change in rank (1-8)
type alias Direction = {
    fileDir = Int32,
    rankDir = Int32
}

def fileToString(file: Int32): String = {
    match file {
        case 0 => "a"
        case 1 => "b"
        case 2 => "c"
        case 3 => "d"
        case 4 => "e"
        case 5 => "f"
        case 6 => "g"
        case 7 => "h"
        case _ => "?"
    }
}

def rankToString(rank: Int32): String = {
    match rank {
        case 0 => "1"
        case 1 => "2"
        case 2 => "3"
        case 3 => "4"
        case 4 => "5"
        case 5 => "6"
        case 6 => "7"
        case 7 => "8"
        case _ => "?"
    }
}

def positionToString(pos: Position): String = {
    "${fileToString(pos#file)}${rankToString(pos#rank)}"
}

enum CastleVariant {
    case Long
    case Short
}

enum MoveType {
    case Move(Movement)
    case DoubleMove(Movement)
    case Capture(Movement, Piece.Kind)
    case Promotion(MoveType, Piece.Kind)
    case Castle(CastleVariant)
    case EnPassant(Movement, Position)
}

pub mod Move {
    def addDirection(pos: Position, dir: Direction): Position =
        {file =  pos#file + dir#fileDir, rank = pos#rank + dir#rankDir}

    def moveDirection(color: Piece.Color, start: Position, dir: Direction): List[Position] \ Board = {
        def aux(cur: Position, acc: List[Position]): List[Position] = {
            if (not Board.onBoard(cur)) acc
            else
            match Board.pieceAt(cur) {
                case None => aux(addDirection(cur, dir), cur :: acc)
                case Some(Piece.Piece(c, _)) =>
                    if (c != color) (cur :: acc) else acc
            }
        };
        aux(addDirection(start, dir), Nil)
        |> List.reverse
    }

    def getOrtho(color: Piece.Color, start: Position): List[Position] \ Board = {
        let up = moveDirection(color, start, {fileDir = 0, rankDir = 1});
        let down = moveDirection(color, start, {fileDir = 0, rankDir = -1});
        let left = moveDirection(color, start, {fileDir = -1, rankDir = 0});
        let right = moveDirection(color, start, {fileDir = 1, rankDir = 0});
        up ++ down ++ left ++ right
    }

    def getDiag(color: Piece.Color, start: Position): List[Position] \ Board = {
        let upLeft = moveDirection(color, start, {fileDir = -1, rankDir = 1});
        let upRight = moveDirection(color, start, {fileDir = 1, rankDir = 1});
        let downLeft = moveDirection(color, start, {fileDir = -1, rankDir = -1});
        let downRight = moveDirection(color, start, {fileDir = 1, rankDir = -1});
        upLeft ++ upRight ++ downLeft ++ downRight
    }

    def pawn(color: Piece.Color, start: Position, hasMoved: Bool): List[MoveType] \ Board = {
        use Piece.Color;
        let forwardDir = match color {
            case Color.White => -1
            case Color.Black => 1
        };
        let oneStep = addDirection(start, {fileDir = 0, rankDir = forwardDir});
        let twoStep = addDirection(start, {fileDir = 0, rankDir = 2 * forwardDir});
        // check for forward moves
        let forwardMoves =
            match Board.pieceAt(oneStep) {
                case None if Board.onBoard(oneStep) => Nil
                case None if not hasMoved => 
                    match Board.pieceAt(twoStep) {
                        case None => List#{
                            MoveType.Move({prev = start, end = oneStep}),
                            MoveType.DoubleMove({prev = start, end = twoStep})
                        }
                        case Some(_) => List#{MoveType.Move({prev = start, end = oneStep})}
                    }
                case None => List#{MoveType.Move({prev = start, end = oneStep})}
                case Some(_) => Nil
            };
            
        
        // check for attack moves
        let attackMoves = List#{
            addDirection(start, {fileDir = -1, rankDir = forwardDir}),
            addDirection(start, {fileDir = 1, rankDir = forwardDir})
        } |>
        List.foldLeft((acc, pos) -> {
            match Board.pieceAt(pos) {
                case Some(Piece.Piece(c, k)) if c != color =>
                    MoveType.Capture({prev = start, end = pos}, k) :: acc
                case _ => acc
            }
        }, Nil);

        let enpassantMoves = List#{
            addDirection(start, {fileDir = -1, rankDir = 0}),
            addDirection(start, {fileDir = 1, rankDir = 0})
        } |>
        List.filter(pos -> {
            match Board.pieceAt(pos) {
                case None => false
                case Some(Piece.Piece(c, Piece.Kind.Pawn({movedTwo | _}))) => 
                    movedTwo == Board.getMoveNumber() and c != color
                case _ => false
            }}) |>
        List.map(piecePosition -> 
            MoveType.EnPassant(
                {
                    prev = start,
                    end = addDirection(piecePosition, {fileDir = 0, rankDir = forwardDir})
                }, 
                piecePosition
            )
        );

        let promotionMoves = forwardMoves ++ attackMoves |>
        List.filter(move -> match move {
            case MoveType.Move({prev = _, end}) =>
                match color {
                    case Color.White => end#rank == 0
                    case Color.Black => end#rank == 7
                }
            case _ => false      
        }) |>  List.map(move -> MoveType.Promotion(move)) |>
        List.map(move -> List#{
            move(Piece.Kind.Queen),
            move(Piece.Kind.Rook({hasMoved = true})),
            move(Piece.Kind.Bishop),
            move(Piece.Kind.Knight)
        }) |> List.flatten;

        forwardMoves ++ attackMoves ++ enpassantMoves ++ promotionMoves
    }

    def king(color: Piece.Color, start: Position, _hasMoved: Bool): List[MoveType] \ Board = {
        // normal king moves
        let normalMoves = List#{
            {fileDir = -1, rankDir = -1},
            {fileDir = 0, rankDir = -1},
            {fileDir = 1, rankDir = -1},
            {fileDir = -1, rankDir = 0},
            {fileDir = 1, rankDir = 0},
            {fileDir = -1, rankDir = 1},
            {fileDir = 0, rankDir = 1},
            {fileDir = 1, rankDir = 1}
        } |>
        List.map(dir -> addDirection(start, dir)) |>
        List.filter(pos -> Board.onBoard(pos)) |>
        List.filter(pos -> {
            match Board.pieceAt(pos) {
                case None => true
                case Some(Piece.Piece(otherC, _)) => otherC != color
            }
        }) |>
        List.map(endPos -> MoveType.Move({prev = start, end = endPos}));
        // castling moves ignored for now
        normalMoves
    }

    pub def findMoves(position: Position): List[MoveType] \ Board = {
        use Piece.Kind;
        let pieceOpt = Board.pieceAt(position);
        match pieceOpt {
            case None => Nil
            case Some(Piece.Piece(c, k)) =>   
                match k {
                    case Kind.Pawn({hasMoved, movedTwo = _}) =>
                        pawn(c, position, hasMoved)
                    case Kind.Rook(_) =>
                        getOrtho(c, position) |>
                        List.map(endPos -> MoveType.Move({prev = position, end = endPos}))
                    case Kind.Knight =>
                        List#{ // knight moves
                            {fileDir = 1, rankDir = 2},
                            {fileDir = 2, rankDir = 1},
                            {fileDir = -1, rankDir = 2},
                            {fileDir = -2, rankDir = 1},
                            {fileDir = 1, rankDir = -2},
                            {fileDir = 2, rankDir = -1},
                            {fileDir = -1, rankDir = -2},
                            {fileDir = -2, rankDir = -1}
                        } |>
                        List.map(dir -> addDirection(position, dir)) |>
                        List.filter(pos -> Board.onBoard(pos)) |>
                        List.filter(pos -> {
                            match Board.pieceAt(pos) {
                                case None => true
                                case Some(Piece.Piece(otherC, _)) => otherC != c
                            }
                        }) |>
                        List.map(endPos -> MoveType.Move({prev = position, end = endPos}))                  
                    case Kind.Bishop =>
                        getDiag(c, position) |>
                        List.map(endPos -> MoveType.Move({prev = position, end = endPos}))
                    case Kind.Queen => 
                        (getOrtho(c, position) ++ getDiag(c, position)) |>
                        List.map(endPos -> MoveType.Move({prev = position, end = endPos}))
                    case Kind.King({hasMoved}) => king(c, position, hasMoved)
                }  
        }
    }

    def findAllMoves(color: Piece.Color): List[MoveType] \ Board = {
        List.range(0,8) |> 
        List.flatMap(rank -> 
            List.range(0,8) |>
            List.map(file -> {file = file, rank = rank})
        ) |>
        List.flatMap(pos -> {
            match Board.pieceAt(pos) {
                case Some(Piece.Piece(c, _)) if c == color =>
                    findMoves(pos)
                case _ => Nil
            }
        })
    }


    pub def findBestMove(color: Piece.Color): Option[MoveType] \ Board = {
        let allMoves = findAllMoves(color);


        ???
    }
     
    // assumes all moves are disambiguous
    def notatePrev(prev: Position): String \ Board = {
        match Board.pieceAt(prev) {
            case Some(Piece.Piece(_, Piece.Kind.Pawn(_))) => ""
            case Some(Piece.Piece(_, k)) => "${k}"
            case None => "error"
        }
    }
    // Notates a move in standard algebraic notation.
    // assumes the move is legal.
    pub def notateMove(move: MoveType): String \ Board = {
        match move {
            case MoveType.DoubleMove({prev, end}) =>
                "${notatePrev(prev)}${positionToString(end)}"
            case MoveType.Move({prev, end}) =>
                "${notatePrev(prev)}${positionToString(end)}"
            case MoveType.Capture({prev, end}, _) =>
                "${notatePrev(prev)}x${positionToString(end)}"
            case MoveType.Promotion(move_, promoKind) =>
                "${notateMove(move_)}=${promoKind}"
            case MoveType.Castle(variant) =>
                match variant {
                    case CastleVariant.Short => "O-O"
                    case CastleVariant.Long => "O-O-O"
                }
            case MoveType.EnPassant({prev, end}, _) =>
                "${fileToString(prev#file)}x${positionToString(end)}"
        }
    }
}

