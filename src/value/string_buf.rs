use std::fmt::Debug;
use std::hash::Hash;
use std::sync::{Arc, Mutex};

use super::RotoString;

#[derive(Clone, Default)]
pub struct StringBuf(Arc<Mutex<std::string::String>>);

impl Hash for StringBuf {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        self.0.lock().unwrap().hash(state);
    }
}

impl Debug for StringBuf {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let s = self.0.lock().unwrap();
        Debug::fmt(&*s, f)
    }
}

impl StringBuf {
    pub fn new() -> Self {
        Self(Default::default())
    }

    pub fn from(s: RotoString) -> Self {
        Self(Arc::new(Mutex::new(s.as_ref().to_owned())))
    }

    pub fn push_char(self, c: char) {
        self.0.lock().unwrap().push(c)
    }

    pub fn push_string(self, s: RotoString) {
        self.0.lock().unwrap().push_str(&s);
    }

    #[expect(clippy::wrong_self_convention)]
    pub fn as_string(self) -> RotoString {
        let s = self.0.lock().unwrap();
        (&**s).into()
    }
}

impl PartialEq for StringBuf {
    fn eq(&self, other: &Self) -> bool {
        if Arc::ptr_eq(&self.0, &other.0) {
            return true;
        }
        *self.0.lock().unwrap() == *other.0.lock().unwrap()
    }
}
