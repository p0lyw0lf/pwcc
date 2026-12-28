use crate::span::Spanned;

pub trait Wrapper {
    type Wrap<T>;
    type Residual;

    fn unwrap<T>(w: Self::Wrap<T>) -> (T, Self::Residual);
    fn unwrap_mut<T>(w: &mut Self::Wrap<T>) -> &mut T;

    fn wrap<T, R>(t: T, r: R) -> Self::Wrap<T>
    where
        Self::Residual: FromResidual<R>;
}

/// Like [`std::convert::From`], but avoids conflicts
pub trait FromResidual<T> {
    fn from_residual(t: T) -> Self;
}

impl<T> FromResidual<T> for () {
    fn from_residual(_residual: T) {}
}

impl<T, U> FromResidual<T> for (U, ())
where
    U: FromResidual<T>,
{
    fn from_residual(t: T) -> Self {
        (U::from_residual(t), ())
    }
}

/// For writing base implementations of [`IntoResidual`] and [`FromResidual`], avoiding orphan rule
/// stuff.
///
/// ```
/// struct Extra;
/// pwcc_util::residual!(Extra);
/// ```
#[macro_export]
macro_rules! residual {
    ($ty:ty) => {
        impl $crate::ast::wrap::FromResidual<$ty> for $ty {
            fn from_residual(residual: Self) -> Self {
                residual
            }
        }
    };
}

pub struct Owned;
impl Wrapper for Owned {
    type Wrap<T> = T;
    type Residual = ();

    fn unwrap<T>(t: T) -> (T, ()) {
        (t, ())
    }
    fn unwrap_mut<T>(t: &mut T) -> &mut T {
        t
    }

    fn wrap<T, R>(t: T, _r: R) -> T
    where
        (): FromResidual<R>,
    {
        t
    }
}

pub struct Boxed<W>(core::marker::PhantomData<W>);
impl<W: Wrapper> Wrapper for Boxed<W> {
    type Wrap<T> = Box<W::Wrap<T>>;
    type Residual = W::Residual;

    fn unwrap<T>(w: <Self as Wrapper>::Wrap<T>) -> (T, W::Residual) {
        W::unwrap(*w)
    }
    fn unwrap_mut<T>(w: &mut <Self as Wrapper>::Wrap<T>) -> &mut T {
        W::unwrap_mut(w.as_mut())
    }

    fn wrap<T, R>(t: T, r: R) -> Self::Wrap<T>
    where
        Self::Residual: FromResidual<R>,
    {
        Box::new(W::wrap(t, r))
    }
}

impl<W: Wrapper> Wrapper for Spanned<W>
where
    W::Residual: FromResidual<W::Residual>,
{
    type Wrap<T> = Spanned<W::Wrap<T>>;
    type Residual = (crate::span::Span, W::Residual);

    fn unwrap<T>(w: <Self as Wrapper>::Wrap<T>) -> (T, Self::Residual) {
        let (t, r) = W::unwrap(w.data);
        (t, (w.span, r))
    }
    fn unwrap_mut<T>(w: &mut <Self as Wrapper>::Wrap<T>) -> &mut T {
        W::unwrap_mut(&mut w.data)
    }

    fn wrap<T, R>(t: T, r: R) -> Self::Wrap<T>
    where
        Self::Residual: FromResidual<R>,
    {
        let (span, r) = <Self::Residual as FromResidual<R>>::from_residual(r);
        crate::span::Spanned {
            data: W::wrap(t, r),
            span,
        }
    }
}
