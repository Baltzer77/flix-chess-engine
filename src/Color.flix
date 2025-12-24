pub enum Color with Eq {
    case White
    case Black
}

pub mod Color {
    pub def opposite(color: Color): Color = match color {
        case Color.White => Color.Black
        case Color.Black => Color.White
    }
}