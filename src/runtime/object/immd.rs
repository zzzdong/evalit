use std::fmt;

#[derive(Debug, Clone, Copy)]
pub struct Immd(pub isize);

impl fmt::Display for Immd {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "Immd({})", self.0)
    }
}
