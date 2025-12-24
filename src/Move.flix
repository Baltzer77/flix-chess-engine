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

def stringToPosition(s: String): Result[String, Position] = {
    if (String.length(s) != 2) {
        Err("Position string must be 2 characters long")
    } else {
        let fileChar = String.charAt(0, s);
        let rankChar = String.charAt(1, s);
        let file = match fileChar {
            case 'a' => 0
            case 'b' => 1
            case 'c' => 2
            case 'd' => 3
            case 'e' => 4
            case 'f' => 5
            case 'g' => 6
            case 'h' => 7
            case _ => -1
        };
        let rank = match rankChar {
            case '1' => 0
            case '2' => 1
            case '3' => 2
            case '4' => 3
            case '5' => 4
            case '6' => 5
            case '7' => 6
            case '8' => 7
            case _ => -1
        };
        if ((file >= 0) and (rank >= 0)) {
            Ok({file = file, rank = rank})
        } else {
            Err("Invalid position string")
        }
    }
}

def positionEq(pos1: Position, pos2: Position): Bool = {
    (pos1#file == pos2#file) and (pos1#rank == pos2#rank)
}

def positionToString(pos: Position): String = {
    "${fileToString(pos#file)}${rankToString(pos#rank)}"
}

enum CastleVariant with Eq{
    case Long
    case Short
}

enum MoveType{
    case Move(Movement)
    case Capture(Movement, Piece)
    case Promotion(MoveType, Piece.Kind) // the pawns first move number
    case Castle(CastleVariant)
    case EnPassant(Movement, Position)
}

instance Eq[MoveType] {
    pub def eq(m1: MoveType, m2: MoveType): Bool = {
        match (m1, m2) {
            case (MoveType.Move(mv1), MoveType.Move(mv2)) =>
                positionEq(mv1#prev, mv2#prev) and positionEq(mv1#end, mv2#end)
            case (MoveType.Capture(mv1, p1), MoveType.Capture(mv2, p2)) =>
                positionEq(mv1#prev, mv2#prev) and positionEq(mv1#end, mv2#end) and (p1 == p2)
            case (MoveType.Promotion(mv1, k1), MoveType.Promotion(mv2, k2)) =>
                (mv1 == mv2) and (k1 == k2)
            case (MoveType.Castle(v1), MoveType.Castle(v2)) =>
                v1 == v2
            case (MoveType.EnPassant(mv1, pos1), MoveType.EnPassant(mv2, pos2)) =>
                positionEq(mv1#prev, mv2#prev) and positionEq(mv1#end, mv2#end) and positionEq(pos1, pos2)
            case _ => false
        }
    }
}

pub mod Move {
    def addDirection(pos: Position, dir: Direction): Position =
        {file =  pos#file + dir#fileDir, rank = pos#rank + dir#rankDir}

    def moveDirection(color: Color, start: Position, dir: Direction): List[Position] \ Board = {
        def aux(cur: Position, acc: List[Position]): List[Position] = {
            if (not Board.onBoard(cur)) acc
            else
            match Board.pieceAt(cur) {
                case None => aux(addDirection(cur, dir), cur :: acc)
                case Some(Piece.Piece(c, _, _)) =>
                    if (c != color) (cur :: acc) else acc
            }
        };
        aux(addDirection(start, dir), Nil)
        |> List.reverse
    }

    def getOrtho(color: Color, start: Position): List[Position] \ Board = {
        let up = moveDirection(color, start, {fileDir = 0, rankDir = 1});
        let down = moveDirection(color, start, {fileDir = 0, rankDir = -1});
        let left = moveDirection(color, start, {fileDir = -1, rankDir = 0});
        let right = moveDirection(color, start, {fileDir = 1, rankDir = 0});
        up ++ down ++ left ++ right
    }

    def getDiag(color: Color, start: Position): List[Position] \ Board = {
        let upLeft = moveDirection(color, start, {fileDir = -1, rankDir = 1});
        let upRight = moveDirection(color, start, {fileDir = 1, rankDir = 1});
        let downLeft = moveDirection(color, start, {fileDir = -1, rankDir = -1});
        let downRight = moveDirection(color, start, {fileDir = 1, rankDir = -1});
        upLeft ++ upRight ++ downLeft ++ downRight
    }

    def pawn(color: Color, start: Position, firstMove: Int32): List[MoveType] \ Board = {
        let forwardDir = match color {
            case Color.White => 1
            case Color.Black => -1
        };
        let oneStep = addDirection(start, {fileDir = 0, rankDir = forwardDir});
        let twoStep = addDirection(start, {fileDir = 0, rankDir = 2 * forwardDir});
        // check for forward moves
        let forwardMoves =
            match Board.pieceAt(oneStep) {
                case None if not Board.onBoard(oneStep) => Nil
                case None if firstMove == -1 => // hasn't moved yet
                    match Board.pieceAt(twoStep) {
                        case None => List#{
                            MoveType.Move({prev = start, end = oneStep}),
                            MoveType.Move({prev = start, end = twoStep})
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
                case Some(Piece.Piece(c, k, fm)) if c != color =>
                    MoveType.Capture({prev = start, end = pos}, Piece.Piece(c, k, fm)) :: acc
                case _ => acc
            }
        }, Nil);

        let enpassantMoves = List#{
            addDirection(start, {fileDir = -1, rankDir = 0}),
            addDirection(start, {fileDir = 1, rankDir = 0})
        } |>
        List.foldLeft((acc, pos) -> {
            let finalPos = addDirection(pos, {fileDir = 0, rankDir = forwardDir});
            let canEnpassent = match Board.pieceAt(pos) {
                case Some(Piece.Piece(c, Piece.Kind.Pawn, {firstMove = fm})) => 
                    (c != color) and (fm == Board.getMoveNo() - 1) and {
                    // check if last move was a two step pawn move to this position
                    match Board.getPrevMove() {
                        case Some(MoveType.Move({prev, end})) =>
                            positionEq(end, pos) and (end#rank - prev#rank == (-2 * forwardDir))
                        case _ => false
                    }
                }
                case _ => false 
            };
            match Board.pieceAt(finalPos) {
                case None if canEnpassent =>
                    MoveType.EnPassant(
                        {prev = start, end = finalPos}, 
                        pos
                    ) :: acc
                case _ => acc
            }
            }, Nil);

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
            move(Piece.Kind.Rook),
            move(Piece.Kind.Bishop),
            move(Piece.Kind.Knight)
        }) |> List.flatten;

        forwardMoves ++ attackMoves ++ enpassantMoves ++ promotionMoves
    }

    def positionsToMoves(color: Color, start: Position, positions: List[Position]) : List[MoveType] \ Board = {
        positions |>
        List.foldLeft((acc, pos) -> {
            match Board.pieceAt(pos) {
                case None => MoveType.Move({prev = start, end = pos}) :: acc
                case Some(Piece.Piece(c, k, fm)) if c != color =>
                    MoveType.Capture({prev = start, end = pos}, Piece.Piece(c, k, fm)) :: acc
                case _ => acc
            }
        }, Nil)
    }

    def knight(color: Color, start: Position): List[MoveType] \ Board = {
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
        List.map(dir -> addDirection(start, dir)) |>
        List.filter(pos -> Board.onBoard(pos)) |>
        positionsToMoves(color, start)
    }

    def king(color: Color, start: Position, _hasMoved: Bool): List[MoveType] \ Board = {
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
        positionsToMoves(color, start);
        // castling moves ignored for now
        normalMoves
    }


    pub def findMoves(position: Position): List[MoveType] \ Board = {
        use Piece.Kind;
        let pieceOpt = Board.pieceAt(position);
        match pieceOpt {
            case None => Nil
            case Some(Piece.Piece(c, k, {firstMove})) =>   
                match k {
                    case Kind.Pawn =>
                        pawn(c, position, firstMove)
                    case Kind.Knight =>
                        knight(c, position)
                    case Kind.Rook =>
                        getOrtho(c, position) |>
                        positionsToMoves(c, position)
                    case Kind.Bishop =>
                        getDiag(c, position) |>
                        positionsToMoves(c, position)
                    case Kind.Queen => 
                        (getOrtho(c, position) ++ getDiag(c, position)) |>
                        positionsToMoves(c, position)
                    case Kind.King => 
                        king(c, position, firstMove != -1)
                }  
        }
    }

    pub def findAllMoves(color: Color): List[MoveType] \ Board = {
        List.range(0,8) |> 
        List.flatMap(rank -> 
            List.range(0,8) |>
            List.map(file -> {file = file, rank = rank})
        ) |>
        List.flatMap(pos -> {
            match Board.pieceAt(pos) {
                case Some(Piece.Piece(c, _, _)) if c == color =>
                    findMoves(pos)
                case _ => 
                    Nil
            }
        })
    }

    pub def validMove(move: MoveType): Bool \ Board = {
        let possibleMoves = findAllMoves(Color.White);
        List.exists(m -> m == move, possibleMoves)
    }


    pub def findBestMove(color: Color): Option[MoveType] \ Board = {
        let allMoves = findAllMoves(color);


        ???
    }

    pub def getMovement(move: MoveType): Option[Movement] = {
        match move {
            case MoveType.Move(m) => Some(m)
            case MoveType.Capture(m, _) => Some(m)
            case MoveType.Promotion(m, _) => getMovement(m)
            case MoveType.Castle(_) => None
            case MoveType.EnPassant(m, _) => Some(m)
        }
    }
     
    // assumes all moves are ambigous
    def notatePrev(prev: Position): String \ Board = {
        match Board.pieceAt(prev) {
            case Some(Piece.Piece(_, Piece.Kind.Pawn, _)) => ""
            case Some(Piece.Piece(_, k, _)) => "${k}"
            case None => "error"
        }
        +
        "${positionToString(prev)}"
    }
    // Notates a move in standard algebraic notation.
    // assumes the move is legal.
    pub def notateMove(move: MoveType): String \ Board = {
        match move {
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

    def _charIsKind(c: Char): Bool = {
        match c {
            case 'Q' => true
            case 'R' => true
            case 'B' => true
            case 'N' => true
            case 'K' => true
            case _ => false
        }
    }

    enum CaptureKind {
        case NonCapture
        case Capture
        case EnPassant
    }

    def _captureKindFromChar(c: Char): Result[String, CaptureKind] = {
        match c {
            case 'x' => Ok(CaptureKind.Capture)
            case 'e' => Ok(CaptureKind.EnPassant)
            case 'n' => Ok(CaptureKind.NonCapture)
            case _ => Err("Invalid capture kind character")
        }
    }

    // format is e2e4 for move
    // e2e4x for capture


    pub def moveFromWeirdNotation(notation: String): Result[String, MoveType] = {
        match notation {
            case "O-O" => Ok(MoveType.Castle(CastleVariant.Short))
            case "O-O-O" => Ok(MoveType.Castle(CastleVariant.Long))
            case _ =>
            {
                forM (
                    prev <- stringToPosition(String.slice(start =0, end =2, notation));
                    end <- stringToPosition(String.slice(start =2, end =4, notation))
                 ) yield {
                    MoveType.Move({prev = prev, end = end})
                }
            }
        }        
    }
}
