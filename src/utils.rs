use std::iter::Peekable;

pub trait Second<T> {
    fn second(self) -> Option<T>;
}

impl<T, U> Second<T> for Option<(U, T)> {
    fn second(self) -> Option<T> {
        self.map(|(_, result)| result)
    }
}

/// [`Peekable`] but with ability to peek two items ahead
pub struct DoublePeekable<I: Iterator> {
    iter: Peekable<I>,
    first_peeked: Option<I::Item>,
}

impl<I: Iterator> DoublePeekable<I> {
    pub fn new(iter: I) -> Self {
        Self {
            iter: iter.peekable(),
            first_peeked: None,
        }
    }

    pub fn peek(&mut self) -> Option<&I::Item> {
        if self.first_peeked.is_some() {
            self.first_peeked.as_ref()
        } else {
            self.iter.peek()
        }
    }

    pub fn peek2(&mut self) -> Option<&I::Item> {
        if self.first_peeked.is_none() {
            self.first_peeked = self.iter.next();
        }
        self.first_peeked.as_ref()?;
        self.iter.peek()
    }
}

impl<I: Iterator> Iterator for DoublePeekable<I> {
    type Item = I::Item;

    fn next(&mut self) -> Option<Self::Item> {
        if let Some(item) = self.first_peeked.take() {
            Some(item)
        } else {
            self.iter.next()
        }
    }
}

pub fn camel_to_snake(input: &str) -> Option<String> {
    if !input.chars().any(|c| c.is_uppercase()) {
        return None;
    }

    let mut result = String::with_capacity(input.len() + 4);
    for (i, c) in input.chars().enumerate() {
        if c.is_uppercase() {
            if i > 0 {
                result.push('_');
            }
            for lc in c.to_lowercase() {
                result.push(lc);
            }
        } else {
            result.push(c);
        }
    }
    Some(result)
}

#[cfg(test)]
mod tests {
    use super::DoublePeekable;

    #[test]
    fn test_double_peekable() {
        let mut iter = DoublePeekable::new(['a', 'b'].into_iter());
        assert_eq!(iter.peek(), Some(&'a'));
        assert_eq!(iter.peek2(), Some(&'b'));
        assert_eq!(iter.peek(), Some(&'a'));
        assert_eq!(iter.next(), Some('a'));
        assert_eq!(iter.peek2(), None);
        assert_eq!(iter.peek(), Some(&'b'));
        assert_eq!(iter.next(), Some('b'));
        assert_eq!(iter.next(), None);
    }
}
