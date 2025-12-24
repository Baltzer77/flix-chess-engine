pub enum Piece(Color, Piece.Kind, {firstMove = Int32})

instance ToString[Piece] {
    pub def toString(p: Piece): String = {
        match p {
            case Piece.Piece(c, k, _) => 
                match c {
                    case Color.White => "${k}"
                    case Color.Black => String.toLowerCase("${k}")
                }
        }  
    }
}

instance Eq[Piece] {
    pub def eq(p1: Piece, p2: Piece): Bool = {
        match (p1, p2) {
            case (Piece.Piece(c1, k1, {firstMove=fm1}), Piece.Piece(c2, k2, {firstMove=fm2})) => 
                (c1 == c2) and (k1 == k2) and (fm1 == fm2)
        }
    }
}

pub mod Piece {
    pub enum Kind with Eq {
        case Pawn
        case Rook
        case Knight
        case Bishop
        case Queen
        case King
    }

    instance ToString[Kind] {
        pub def toString(k: Kind): String = match k {
            case Kind.Pawn => "P"
            case Kind.Rook => "R"
            case Kind.Knight => "N"
            case Kind.Bishop => "B"
            case Kind.Queen => "Q"
            case Kind.King => "K"
        }
    }
    
    // sets the firstMove field of a piece if it has not been set yet
    pub def setFirstMove(piece: Piece, moveNo: Int32): Piece = {
        match piece {
            case Piece.Piece(c, k, {firstMove = fm}) if fm == -1 => 
                Piece.Piece(c, k, {firstMove = moveNo})
            case _ => piece
        }
    }

}
