pub fn f(x: u32) -> u32 {
    x
}

pub struct S;

impl Clone for S {
    fn clone(&self) -> S {
        S
    }
}
