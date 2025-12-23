
pub enum Piece(Piece.Color, Piece.Kind)

instance ToString[Piece] {
    pub def toString(p: Piece): String = {
        use Piece.Color;
        match p {
            case Piece.Piece(c, k) => 
                match c {
                    case Color.White => "${k}"
                    case Color.Black => String.toLowerCase("${k}")
                }
        }  
    }
}

pub mod Piece {

    pub enum Color with Eq{
        case White
        case Black
    }

    pub enum Kind {
        case Pawn({hasMoved = Bool, movedTwo = Int32})
        case Rook({hasMoved = Bool})
        case Knight
        case Bishop
        case Queen
        case King({hasMoved = Bool})
    }

    instance ToString[Kind] {
        pub def toString(k: Kind): String = match k {
            case Kind.Pawn(_) => "P"
            case Kind.Rook(_) => "R"
            case Kind.Knight => "N"
            case Kind.Bishop => "B"
            case Kind.Queen => "Q"
            case Kind.King(_) => "K"
        }
    }

    instance Eq[Kind] {
        pub def eq(a: Kind, b: Kind): Bool = match (a, b) {
            case (Kind.Pawn(_), Kind.Pawn(_)) => true
            case (Kind.Rook(_), Kind.Rook(_)) => true
            case (Kind.Knight, Kind.Knight) => true
            case (Kind.Bishop, Kind.Bishop) => true
            case (Kind.Queen, Kind.Queen) => true
            case (Kind.King(_), Kind.King(_)) => true
            case _ => false
        }
    }

}
