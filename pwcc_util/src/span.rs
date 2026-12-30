use std::fmt::Display;

use functional::Semigroup;

/// Newtype for miette::SourceSpan that allows it to be grown. Also has a representation that's
/// easier for me to work with, despite being less safe
#[derive(Copy, Clone, Debug, Eq, PartialEq, Ord, PartialOrd, Hash)]
pub struct Span {
    start: usize,
    /// MUST be >= self.start
    end: usize,
}

impl Span {
    pub const fn empty() -> Self {
        Self { start: 0, end: 0 }
    }
}

impl Semigroup for Span {
    fn sconcat(&mut self, other: Self) {
        if *self == Span::empty() {
            *self = other;
        } else if other == Span::empty() {
            // Do nothing.
        } else {
            self.start = std::cmp::min(self.start, other.start);
            self.end = std::cmp::max(self.end, other.end);
        }
    }
}

impl Display for Span {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "({}, {})", self.start, self.end)
    }
}

#[allow(clippy::from_over_into)]
impl Into<miette::SourceSpan> for Span {
    fn into(self) -> miette::SourceSpan {
        (self.start, self.end - self.start).into()
    }
}

#[allow(clippy::from_over_into)]
impl Into<miette::SourceSpan> for &Span {
    fn into(self) -> miette::SourceSpan {
        (*self).into()
    }
}

impl<T> From<T> for Span
where
    miette::SourceSpan: From<T>,
{
    fn from(value: T) -> Self {
        let s = miette::SourceSpan::from(value);
        Self {
            start: s.offset(),
            end: s.offset() + s.len(),
        }
    }
}

crate::residual!(Span);

#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct Spanned<T> {
    pub data: T,
    pub span: Span,
}

impl<T> Spanned<T> {
    pub fn into<U>(self) -> U
    where
        T: Into<U>,
    {
        self.data.into()
    }
}

/// Trait to extract the Span from a given node, without needing to go thru an `Into`
/// implementation.
pub trait Spanning {
    fn span(&self) -> Span;
}

impl<T> Spanning for Spanned<T> {
    fn span(&self) -> Span {
        self.span
    }
}

/// A macro for deriving trivial implementations of `Spanning`, for placeholder nodes and such.
#[macro_export]
macro_rules! spanning_empty {
    ($node:ident) => {
        impl $crate::span::Spanning for $node {
            fn span(&self) -> $crate::span::Span {
                $crate::span::Span::empty()
            }
        }
    };
}

impl<T> Spanning for (T, Span) {
    fn span(&self) -> Span {
        self.1
    }
}

impl<T> Spanning for Box<T>
where
    T: Spanning,
{
    fn span(&self) -> Span {
        (**self).span()
    }
}

impl<T> Spanning for Option<T>
where
    T: Spanning,
{
    fn span(&self) -> Span {
        match self {
            Some(v) => v.span(),
            None => Span::empty(),
        }
    }
}

impl<T> Spanning for Vec<T>
where
    T: Spanning,
{
    fn span(&self) -> Span {
        let mut out = Span::empty();
        for v in self.iter() {
            out.sconcat(v.span());
        }
        out
    }
}
