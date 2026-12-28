pub mod wrap;

#[macro_export]
macro_rules! mk_ast {
    ($vis:vis mod $mod_name:ident { $($tt:tt)* }) => {
        $vis mod $mod_name {
            use super::*;
            use functional::Functor;
            $crate::mk_scheme!(@nodes { $($tt)* });
        }
    };
    (@nodes { $(
        $($s_vis:vis struct $s_name:ident { $($s_tt:tt)* })?
        $($e_vis:vis enum $e_name:ident { $($e_tt:tt)* })?
        ;
    )* }) => {
        $(
            $($crate::mk_scheme!($s_vis struct $s_name { $($s_tt)* });)?
            $($crate::mk_scheme!($e_vis enum $e_name { $($e_tt)* });)?
        )*
        $crate::mk_scheme!(@scheme { $(
            $($s_name,)?
            $($e_name,)?
        )* });
    };
    ($s_vis:vis struct $s_name:ident { $(
        $vis:vis
        $($a_name:ident : ($a_sub:ty))?
        $($b_name:ident : <$b_sub:ident>)?
        $($c_name:ident : [$c_monad:ident < $c_sub:ident >])?
        ,
    )* }) => {

#[derive(Debug)]
#[cfg_attr(test, derive(PartialEq))]
$s_vis struct $s_name<S: Scheme> { $(
    $($vis $a_name : $a_sub,)?
    $($vis $b_name : S::$b_sub,)?
    $($vis $c_name : $c_monad<S::$c_sub>,)?
)* }
impl<SA: Knot> $s_name<SA> {
    pub fn map<SB: Knot>(
        self,
        f: &mut impl Transform<SA, SB>,
    ) -> $s_name<SB> {
        $s_name { $(
            $($a_name : self.$a_name,)?
            $($b_name : f.$b_name(self.$b_name),)?
            $($c_name : Functor::fmap(self.$c_name, |x| f.$c_sub(x)),)?
        )* }
    }
    pub fn fold(
        &mut self,
        v: &mut impl Visit<SA>,
    ) { $(
        $(v.$b_name(&mut self.$b_name);)?
        $(Functor::iter(&mut self.$c_name, |x| f.$c_sub(x));)?
    )* }
}

    };
    ($e_vis:vis struct $e_name:ident { $(
        $($a_name:ident $(( $a_ty:ty ))?)?
        $(<$b_name:ident>)?
        $($c_name:ident [ $c_monad:ident < $c_sub:ident >])?
        ,
    )* }) => {

#[derive(Debug)]
#[cfg_attr(test, derive(PartialEq))]
$e_vis enum $e_name<S: Scheme> { $(
    $($a_name $(( $a_ty ))?,)?
    $($b_name($b_name),)?
    $($c_name($c_monad<$c_sub>),)?
)* }

impl<SA: Knot> $e_name<SA> {
    pub fn map<SB: Knot>(
        self,
        f: &mut impl Transform<SA, SB>,
    ) -> $e_name<SB> {
        match self { $(
            $($e_name::$a_name $((a))? => $e_name::$a_name $((a))?,)?
            $($e_name::$b_name(b) => $e_name::$b_name(f.$b_name(b)),)?
            $($e_name::$c_name(c) => $e_name::$c_name(Functor::fmap(c, |x| f.$c_sub(x))),)?
        )* }
    }
    pub fn fold(
        &mut self,
        v: &mut impl Visit<SA>,
    ) {
        match self { $(
            $($e_name::$a_name $((_))? => {},)?
            $($e_name::$b_name(b) => v.$b_name(b),)?
            $($e_name::$c_name(c) => Functor::iter(c, |x| v.$c_sub(x)),)?
        )* }
    }
}

    };
    (@scheme { $($ident:ident ,)* }) => {

pub trait Scheme {
    $(type $ident;)*
}

pub enum Frame<S: Scheme> {
    $($ident($ident<S>),)*
}
#[allow(non_snake_case)]
impl<S: Scheme> Frame<S> {
    $(pub fn $ident(self) -> Option<$ident<S>> {
        match self {
            Self::$ident(i) => Some(i),
            _ => None,
        }
    })*
}

pub enum Node<S: Scheme> {
    $($ident(S::$ident),)*
}
#[allow(non_snake_case)]
impl<S: Scheme> Node<S> {
    $(pub fn $ident(self) -> Option<S::$ident> {
        match self {
            Self::$ident(i) => Some(i),
            _ => None,
        }
    })*
}

pub trait Knot {
    $(type $ident: $crate::ast::wrap::Wrapper;)*
}
impl<T: Knot> Scheme for T {
    $(type $ident = <T::$ident as $crate::ast::wrap::Wrapper>::Wrap<$ident<T>>;)*
}

macro_rules! knot {
    ($D ident:ident < 'ast $D (,)? $D ($D t:ident),* > { all $D wrapper:ty; }) => {
        impl<$D ( $D t  ),* > Knot for $D ident < $D ( $D t ),* > {
            $(type $ident = $D wrapper;)*
        }
    };
    // TODO: make these bounds parse properly
    ($D ident:ident $D (< $D ($D t:ident $D ( : $D bound:path )? ),* >)? { all $D wrapper:ty; }) => {
        impl<$D ($D ( $D t  $D (+ $D bound )? ),* )?> Knot for $D ident $D (< $D ( $D t ),* >)? {
            $(type $ident = $D wrapper;)*
        }
    };
    ($D ident:ident extends < $D inner:ident : Knot > { $D ($D tt:tt)* }) => {
        impl<$D inner: Knot> Knot for $D ident<$D inner> {
            knot!(
                [ $($ident),* ]
                [ $D($D tt)* ]
                $D inner
            );
        }
    };
    ($D ident:ident <'ast , $D ($D t:ident),* > extends $D inner:ty { $D ( $D tt:tt)* }) => {
        impl<$D ( $D t ),* > Knot for $D ident <$D ($D t),* > {
            knot!(
                [ $($ident),* ]
                [ $D($D tt)* ]
                $D inner
            );
        }
    };
    ($D ident:ident $D (< $D ($D t:ident),* >)? extends $D inner:ty { $D ( $D tt:tt)* }) => {
        impl Knot for $D ident $D (< $D ($D t),* >)? {
            knot!(
                [ $($ident),* ]
                [ $D($D tt)* ]
                $D inner
            );
        }
    };
    $(
        ([ $ident $D (,)? $D ($D ident:ident),* ] [ type $ident = $D ty:ty; $D ($D tt:tt)* ] $D inner:ty) => {
            type $ident = $D ty;
            knot!(
                [ $D ($D ident),* ]
                [ $D ($D tt)* ]
                $D inner
            );
        };
        ([ $ident $D (,)? $D ($D ident:ident),* ] [ $D ($D tt:tt)* ] $D inner:ty) => {
            type $ident = <$D inner as Knot>::$ident;
            knot!(
                [ $D ($D ident),* ]
                [ $D ($D tt)* ]
                $D inner
            );
        };
    )*
    ([] [] $D inner:ty) => {};
}
pub(crate) use knot;

pub struct Own;
knot!(Own { all Owned; });

pub struct Const<T>(::core::marker::PhantomData<T>);
knot!(Const<T> { all Consted<T>; });

impl<T> Node<Const<T>> {
    pub fn consted(&self) -> &T {
        match self {
            $(Self::$ident(i) => i,)*
        }
    }
}

#[allow(non_snake_case)]
pub trait Transform<SA: Scheme, SB: Scheme> {
    $(fn $ident(&mut self, i: SA::$ident) -> SB::$ident;)*
}

macro_rules! transform {
    ($D vis:vis fn $D transform_name:ident ( $D ( $D arg:ident : $D arg_ty:ty ),* $D (,)? ) : $D a:ty => $D b:ty { $D ( $D tt:tt )* }) => {
        // TODO: also have generic arguments on the function itself
        #[allow(non_camel_case_types)]
        $D vis struct $D transform_name {
            $D ( $D arg : $D arg_ty , )*
        }
        impl Transform<$D a, $D b> for $D transform_name {
            transform!(
                [ $($ident),* ]
                [ $D ($D tt)* ]
                $D transform_name, $D a, $D b
            );
        }
        $D vis fn $D transform_name($D ( $D arg : $D arg_ty, )* a: Node<$D a>) -> ($D transform_name, Node<$D b>) {
            let mut i = $D transform_name {
                $D ( $D arg, )*
            };
            let b = a.apply_map(&mut i);
            (i, b)
        }
    };
    $(
        ([ $ident $D (,)? $D ($D ident:ident),* ] [ $ident {
            $D (pre = |$D pre_self:ident, $D pre_i:ident| $D pre_impl:tt,)?
            $D (post = |$D post_self:ident, $D post_i:ident| $D post_impl:tt,)?
        }, $D ($D tt:tt)* ] $D transform_name:ident, $D a:ty, $D b:ty) => {
            fn $ident(mut self: &mut Self, i: <$D a as Scheme>::$ident) -> <$D b as Scheme>::$ident {
                $D ( let i = {
                    let $D pre_self = &mut self;
                    let mut $D pre_i = i;
                    $D pre_impl;
                    $D pre_i
                }; )?

                let (i, r) = <$D a as Knot>::$ident::unwrap(i);
                let i = i.map(self);

                $D ( let i = {
                    let $D post_self = self;
                    let $D post_i = i;
                    $D post_impl;
                    $D post_i
                }; )?

                let r = $crate::ast::wrap::FromResidual::from_residual(r);
                let i = <$D b as Knot>::$ident::wrap(i, r);
                i
            }
            transform!(
                [ $D ($D ident),* ]
                [ $D ($D tt)* ]
                $D transform_name, $D a, $D b
            );
        };

        ([ $ident $D (,)? $D ($D ident:ident),* ] [ $D ($D tt:tt)* ] $D transform_name:ident, $D a:ty, $D b:ty) => {
            fn $ident(&mut self, i: <$D a as Scheme>::$ident) -> <$D b as Scheme>::$ident {
                let (i, r) = <$D a as Knot>::$ident::unwrap(i);
                let i = i.map(self);
                let r = $crate::ast::wrap::FromResidual::from_residual(r);
                let i = <$D b as Knot>::$ident::wrap(i, r);
                i
            }
            transform!(
                [ $D ($D ident),* ]
                [ $D ($D tt)* ]
                $D transform_name, $D a, $D b
            );
        };
    )*
    ([] [] $D transform_name:ident, $D a:ty, $D b:ty) => {};
}
pub(crate) use transform;


impl<S: Scheme> Node<S> {
    pub fn apply_map<SB: Scheme>(self, f: &mut impl Transform<S, SB>) -> Node<SB> {
        match self {
            $(Node::$ident(i) => Node::$ident(f.$ident(i)),)*
        }
    }
}
impl<S: Knot> Frame<S> {
    pub fn map<SB: Knot>(self, f: &mut impl Transform<S, SB>) -> Frame<SB> {
        match self {
            $(Frame::$ident(i) => Frame::$ident(<$ident<Own> as Functor>::fmap(i, f)),)*
        }
    }
    pub fn map_simple<V>(self, mut f: impl FnMut(Node<S>) -> V) -> Frame<Const<V>> {
        struct Simple<F>(pub F);
        impl<'c, A: Scheme, B, C: 'c + FnMut(Node<A>) -> B> Transform<A, Const<B>> for Simple<&'c mut C> {
            $(fn $ident(&mut self, i: A::$ident) -> B {
                (self.0)(Node::$ident(i))
            })*
        }
        self.map(&mut Simple(&mut f))
    }
}

#[allow(non_snake_case)]
pub trait Visit<S: Scheme> {
    $(fn $ident(&mut self, i: &mut S::$ident);)*
}

macro_rules! visit {
    ($D vis:vis fn $D visit_name:ident ( $D ( $D arg:ident : $D arg_ty:ty ),* $D (,)? ) : $D scheme:ty { $D ( $D tt:tt )* }) => {
        // TODO: also have generic arguments on the function itself
        #[allow(non_camel_case_types)]
        $D vis struct $D visit_name {
            $D ( $D arg : $D arg_ty , )*
        }
        impl Visit<$D scheme> for $D visit_name {
            visit!(
                [ $($ident),* ]
                [ $D ($D tt)* ]
                $D visit_name, $D scheme
            );
        }
        $D vis fn $D visit_name($D ( $D arg : $D arg_ty, )* a: &mut Node<$D scheme>) -> $D visit_name {
            let mut i = $D visit_name {
                $D ( $D arg, )*
            };
            a.apply_fold(&mut i);
            i
        }
    };
    $(
        ([ $ident $D (,)? $D ($D ident:ident),* ] [ $ident {
            $D (pre = |$D pre_self:ident, $D pre_i:ident| $D pre_impl:tt,)?
            $D (post = |$D post_self:ident, $D post_i:ident| $D post_impl:tt,)?
        }, $D ($D tt:tt)* ] $D visit_name:ident, $D scheme:ty) => {
            fn $ident(&mut self, i: &mut <$D scheme as Scheme>::$ident) {
                $D ( let i = {
                    let $D pre_self = &mut self;
                    let mut $D pre_i = i;
                    $D pre_impl;
                    $D pre_i
                }; )?

                let i = <$D scheme as Knot>::$ident::unwrap_mut(i);
                i.fold(self);

                $D ( {
                    let $D post_self = self;
                    let $D post_i = i;
                    $D post_impl
                }; )?
            }
            visit!(
                [ $D ($D ident),* ]
                [ $D ($D tt)* ]
                $D visit_name, $D scheme
            );
        };

        ([ $ident $D (,)? $D ($D ident:ident),* ] [ $D ($D tt:tt)* ] $D visit_name:ident, $D scheme:ty) => {
            fn $ident(&mut self, i: &mut <$D scheme as Scheme>::$ident) {
                let i = <$D scheme as Knot>::$ident::unwrap_mut(i);
                i.fold(self);
            }
            visit!(
                [ $D ($D ident),* ]
                [ $D ($D tt)* ]
                $D visit_name, $D scheme
            );
        };
    )*
    ([] [] $D visit_name:ident, $D scheme:ty) => {};
}
pub(crate) use visit;

impl<S: Scheme> Node<S> {
    pub fn apply_fold(&mut self, f: &mut impl Visit<S>) {
        match self {
            $(Node::$ident(i) => f.$ident(i),)*
        }
    }
}
impl<S: Knot> Frame<S> {
    pub fn fold(&mut self, f: &mut impl Visit<S>) {
        match self {
            $(Frame::$ident(i) => i.fold(f),)*
        }
    }
}
impl<V> Frame<Const<V>> {
    pub fn fold_const(&mut self, f: impl FnMut(&mut V, &V), acc: V) -> V {
        struct Acc<V, F>{
            acc: V,
            f: F,
        }
        impl<V, F: FnMut(&mut V, &V)> Visit<Const<V>> for Acc<V, F> {
            $(fn $ident(&mut self, i: &mut V) {
                (self.f)(&mut self.acc, i);
            })*
        }

        let mut acc = Acc {
            acc,
            f,
        };
        self.fold(&mut acc);
        acc.acc
    }
}


    };
}
