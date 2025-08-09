
pub trait TokenStream<'a>: Sized {
    fn get_keyword(&self) -> Option<(Self, &str)>;
    fn get_number(&self) -> Option<(Self, f32)>;
    fn get_percentage(&self) -> Option<(Self, f32)>;
    fn get_string(&self) -> Option<(Self, &str)>;
    fn get_unit(&self) -> Option<(Self, f32, &str)>;
    fn get_comma(&self) -> Option<Self>;
    fn get_color(&self) -> Option<(Self, f32, f32, f32, f32)>;
    fn get_literal(&self) -> Option<(Self, &str)>;
    fn get_function(&self) -> Option<(Self, &str)>;
}

pub struct ParseError {
    pub message: String,
}


pub trait Parse: Sized {
    fn parse<'a, T: TokenStream<'a>>(stream: T) -> IResult<Self, T, ParseError>;
}
