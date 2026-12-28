pub trait Functor {
    type This<A>;
    fn fmap<A, B>(this: Self::This<A>, f: impl FnMut(A) -> B) -> Self::This<B>;
    fn iter<A>(this: &mut Self::This<A>, f: impl FnMut(&mut A));
}

impl<Z> Functor for Vec<Z> {
    type This<T> = Vec<T>;
    fn fmap<A, B>(this: Vec<A>, f: impl FnMut(A) -> B) -> Vec<B> {
        this.into_iter().map(f).collect()
    }
    fn iter<A>(this: &mut Vec<A>, mut f: impl FnMut(&mut A)) {
        for i in this.iter_mut() {
            f(i);
        }
    }
}

impl<Z> Functor for Option<Z> {
    type This<T> = Option<T>;
    fn fmap<A, B>(this: Option<A>, f: impl FnMut(A) -> B) -> Option<B> {
        this.map(f)
    }
    fn iter<A>(this: &mut Option<A>, mut f: impl FnMut(&mut A)) {
        for i in this.iter_mut() {
            f(i);
        }
    }
}
