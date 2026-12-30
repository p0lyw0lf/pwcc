pub mod wrap;

#[macro_export]
macro_rules! node {
    ($node:ident < $scheme:ty > { $($tt:tt)* }) => {
        $crate::node!($node<$scheme>((), { _scheme: ::core::marker::PhantomData, $($tt)* }))
    };
    ($node:ident < $scheme:ty > { $($tt:tt)* }, $residual:expr) => {
        $crate::node!($node<$scheme>($residual, { _scheme: ::core::marker::PhantomData, $($tt)* }))
    };
    ($node:ident < $scheme:ty > :: $case:ident $tt:tt) => {
        $crate::node!($node<$scheme>((), :: $case $tt))
    };
    ($node:ident < $scheme:ty > :: $case:ident $tt:tt, $residual:expr) => {
        $crate::node!($node<$scheme>($residual, :: $case $tt))
    };
    ($node:ident < $scheme:ty > ($residual:expr, $($tt:tt)*)) => {
        <<$scheme as Knot>::$node as $crate::ast::wrap::Wrapper>::wrap($node::<$scheme> $($tt)*, $residual)
    };
}

/// Makes an AST that solves the "typing problem" by letting you extend nodes. Also creates
/// recursive transforms for them.
///
/// ```
/// pwcc_util::mk_ast! {
///     struct A {
///         <b: B>,
///     },
///     enum B {
///         <A>,
///         (Nil),
///         [Cons(Option<C>)],
///     },
///     struct C {
///         [a: Vec<A>],
///         (x: i32),
///     },
/// }
///
/// use pwcc_util::ast::wrap::{Boxed, Owned};
/// use pwcc_util::node;
///
/// struct Own;
/// knot!(Own { all Owned; });
/// struct R;
/// knot!(R extends Own {
///     type A = Boxed<Owned>;
/// });
///
/// transform!(fn add_n(amount: i32): R => R {
///     C {
///         pre = |this, c| {
///             c.x += this.amount;
///         },
///     },
/// });
///
/// visit!(fn sum_cx(acc: i32): R {
///     C {
///         post = |this, c| {
///             this.acc += c.x;
///         },
///     },
/// });
///
/// type RA = A<R>;
/// type RB = B<R>;
/// type RC = C<R>;
/// let c = node!(C<R> { a: vec![], x: 1 });
/// let b = node!(B<R>::Cons(Some(c)));
/// let a = node!(A<R> { b });
/// let c = node!(C<R> {
///     a: vec![a],
///     x: 2,
/// });
///
/// let (_, mut c) = add_n(1, Node::C(c));
/// let sum = sum_cx(0, &mut c);
/// assert_eq!(5, sum.acc);
/// ```
#[macro_export]
macro_rules! mk_ast {
    ($( $vis:vis
        $(struct $s_name:ident { $($s_tt:tt)* })?
        $(enum $e_name:ident { $($e_tt:tt)* })?
        ,
    )*) => {
        $(
            $($crate::mk_ast!(struct $vis $s_name { $($s_tt)* });)?
            $($crate::mk_ast!(enum $vis $e_name { $($e_tt)* });)?
        )*
        $crate::mk_ast!(@scheme { $(
            $($s_name,)?
            $($e_name,)?
        )* } @dollar $);
    };
    (struct $outer_vis:vis  $s_name:ident{ $(
        $vis:vis
        $(($a_name:ident : $a_sub:ty))?
        $(<$b_name:ident : $b_sub:ident>)?
        $([$c_name:ident : $c_monad:ident < $c_sub:ident >])?
        ,
    )* }) => {

#[derive(Debug, PartialEq)]
$outer_vis struct $s_name<S: Scheme> {
    _scheme: ::core::marker::PhantomData<S>,
$(
    $($vis $a_name : $a_sub,)?
    $($vis $b_name : S::$b_sub,)?
    $($vis $c_name : $c_monad<S::$c_sub>,)?
)* }
impl<SA: Knot> $s_name<SA> {
    #[allow(unused)]
    pub fn map<SB: Knot>(
        self,
        f: &mut impl Transform<SA, SB>,
    ) -> $s_name<SB> {
        $s_name {
            _scheme: ::core::marker::PhantomData,
        $(
            $($a_name : self.$a_name,)?
            $($b_name : f.$b_sub(self.$b_name),)?
            $($c_name : <$c_monad<SA::$c_sub> as functional::Functor>::fmap(self.$c_name, |x| f.$c_sub(x)),)?
        )* }
    }

    #[allow(unused)]
    pub fn fold(
        &mut self,
        v: &mut impl Visit<SA>,
    ) { $(
        $(v.$b_sub(&mut self.$b_name);)?
        $(<$c_monad<SA::$c_sub> as functional::Functor>::iter(&mut self.$c_name, |x| v.$c_sub(x));)?
    )* }
}

    };
    (enum $outer_vis:vis $e_name:ident { $(
        $(($a_name:ident $(( $a_ty:ty ))?))?
        $(<$b_name:ident>)?
        $([$c_name:ident($c_monad:ident < $c_sub:ident >)])?
        ,
    )* }) => {

#[derive(Debug, PartialEq)]
$outer_vis enum $e_name<S: Scheme> {
    _Scheme(!, ::core::marker::PhantomData<S>),
$(
    $($a_name $(( $a_ty ))?,)?
    $($b_name(S::$b_name),)?
    $($c_name($c_monad<S::$c_sub>),)?
)* }

impl<SA: Knot> $e_name<SA> {
    pub fn map<SB: Knot>(
        self,
        f: &mut impl Transform<SA, SB>,
    ) -> $e_name<SB> {
        match self { $(
            $($e_name::$a_name $((a : $a_ty))? => $e_name::$a_name $(({ let a : $a_ty = a; a }))?,)?
            $($e_name::$b_name(b) => $e_name::$b_name(f.$b_name(b)),)?
            $($e_name::$c_name(c) => $e_name::$c_name(<$c_monad<SA::$c_sub> as functional::Functor>::fmap(c, |x| f.$c_sub(x))),)?
        )*
            $e_name::_Scheme(never, _) => never,
        }
    }
    pub fn fold(
        &mut self,
        v: &mut impl Visit<SA>,
    ) {
        match self {$(
            $($e_name::$a_name $((_ : $a_ty))? => {},)?
            $($e_name::$b_name(b) => v.$b_name(b),)?
            $($e_name::$c_name(c) => <$c_monad<SA::$c_sub> as functional::Functor>::iter(c, |x| v.$c_sub(x)),)?
        )*
            $e_name::_Scheme(never, _) => *never,
        }
    }
}

    };
    (@scheme { $($ident:ident ,)* } @dollar $D:tt) => {

trait Scheme {
    $(type $ident;)*
}

#[allow(dead_code)]
enum Frame<S: Scheme> {
    $($ident($ident<S>),)*
}
#[allow(non_snake_case)]
impl<S: Scheme> Frame<S> {
    $(#[allow(dead_code)]
    pub fn $ident(self) -> Option<$ident<S>> {
        match self {
            Self::$ident(i) => Some(i),
            _ => None,
        }
    })*
}

#[allow(dead_code)]
enum Node<S: Scheme> {
    $($ident(S::$ident),)*
}
#[allow(non_snake_case)]
impl<S: Scheme> Node<S> {
    $(#[allow(dead_code)]
    pub fn $ident(self) -> Option<S::$ident> {
        match self {
            Self::$ident(i) => Some(i),
            _ => None,
        }
    })*
}

trait Knot {
    $(type $ident: $crate::ast::wrap::Wrapper;)*
}
impl<T: Knot> Scheme for T {
    $(type $ident = <T::$ident as $crate::ast::wrap::Wrapper>::Wrap<$ident<T>>;)*
}

#[allow(unused_macros)]
macro_rules! knot {
    ($knot:ident < 'ast $D (,)? $D ($t:ident),* > { all $wrapper:ty; }) => {
        impl< $D ($t),* > Knot for $knot < $D ($t),* > {
            $(type $ident = $wrapper;)*
        }
    };
    // TODO: make these bounds parse properly
    ($knot:ident $D (< $D ($t:ident $D ( : $bound:path )? ),* >)? { all $wrapper:ty; }) => {
        impl<$D ($D ( $t $D (+ $bound )? ),* )?> Knot for $knot $D (< $D ($t),* >)? {
            $(type $ident = $wrapper;)*
        }
    };
    ($knot:ident extends < $inner:ident : Knot > { $D ($tt:tt)* }) => {
        impl<$inner: Knot> Knot for $knot<$inner> {
            knot!(
                [ $($ident),* ]
                [ $D ($tt)* ]
                $inner
            );
        }
    };
    ($knot:ident <'ast $D (,)? $D ($t:ident),* > extends $inner:ty { $D ($tt:tt)* }) => {
        impl< $D ($t),* > Knot for $knot< $D ($t),* > {
            knot!(
                [ $($ident),* ]
                [ $D ($tt)* ]
                $inner
            );
        }
    };
    ($knot:ident $D (< $D ($t:ident),* >)? extends $inner:ty { $D ($tt:tt)* }) => {
        impl Knot for $knot $D (< $D ($t),* >)? {
            knot!(
                [ $($ident),* ]
                [ $D ($tt)* ]
                $inner
            );
        }
    };
    $(
        ([ $ident $D (,)? $D ($rest:ident),* ] [ type $ident = $ty:ty; $D ($tt:tt)* ] $inner:ty) => {
            type $ident = $ty;
            knot!(
                [ $D ($rest),* ]
                [ $D ($tt)* ]
                $inner
            );
        };
        ([ $ident $D (,)? $D ($rest:ident),* ] [ $D ($tt:tt)* ] $inner:ty) => {
            type $ident = <$inner as Knot>::$ident;
            knot!(
                [ $D ($rest),* ]
                [ $D ($tt)* ]
                $inner
            );
        };
    )*
    ([] [] $inner:ty) => {};
}

#[allow(non_snake_case)]
trait Transform<SA: Scheme, SB: Scheme> {
    $(fn $ident(&mut self, i: SA::$ident) -> SB::$ident;)*
}

#[allow(unused_macros)]
macro_rules! transform {
    ($vis:vis fn $transform_name:ident ( $D ($arg:ident : $arg_ty:ty),* $D (,)? ) : $a:ty => $b:ty { $D ($tt:tt)* }) => {
        // TODO: also have generic arguments on the function itself
        #[allow(non_camel_case_types)]
        $vis struct $transform_name {
            $D ($arg : $arg_ty,)*
        }
        impl Transform<$a, $b> for $transform_name {
            transform!(
                [ $($ident),* ]
                [ $D ($tt)* ]
                $transform_name, $a, $b
            );
        }
        $vis fn $transform_name($D ($arg: $arg_ty,)* a: Node<$a>) -> ($transform_name, Node<$b>) {
            let mut i = $transform_name {
                $D ($arg,)*
            };
            let b = a.apply_map(&mut i);
            (i, b)
        }
    };
    $(
        ([ $ident $D (,)? $D ($rest:ident),* ] [ $ident {
            $D (pre = |$pre_self:ident, $pre_i:ident| $pre_impl:tt,)?
            $D (post = |$post_self:ident, $post_i:ident| $post_impl:tt,)?
        }, $D ($tt:tt)* ] $transform_name:ident, $a:ty, $b:ty) => {
            fn $ident(mut self: &mut Self, i: <$a as Scheme>::$ident) -> <$b as Scheme>::$ident {
                $D (let i = {
                    let $pre_self = &mut self;
                    let mut $pre_i = i;
                    $pre_impl;
                    $pre_i
                };)?

                let (i, r) = <<$a as Knot>::$ident as $crate::ast::wrap::Wrapper>::unwrap(i);
                let i = i.map(self);

                $D (let i = {
                    let $post_self = self;
                    let $post_i = i;
                    $post_impl;
                    $post_i
                };)?

                let i = <<$b as Knot>::$ident as $crate::ast::wrap::Wrapper>::wrap(i, r);
                i
            }
            transform!(
                [ $D ($rest),* ]
                [ $D ($tt)* ]
                $transform_name, $a, $b
            );
        };

        ([ $ident $D (,)? $D ($rest:ident),* ] [ $D ($tt:tt)* ] $transform_name:ident, $a:ty, $b:ty) => {
            fn $ident(&mut self, i: <$a as Scheme>::$ident) -> <$b as Scheme>::$ident {
                let (i, r) = <<$a as Knot>::$ident as $crate::ast::wrap::Wrapper>::unwrap(i);
                let i = i.map(self);
                let i = <<$b as Knot>::$ident as $crate::ast::wrap::Wrapper>::wrap(i, r);
                i
            }
            transform!(
                [ $D ($rest),* ]
                [ $D ($tt)* ]
                $transform_name, $a, $b
            );
        };
    )*
    ([] [] $transform_name:ident, $a:ty, $b:ty) => {};
}

impl<S: Scheme> Node<S> {
    #[allow(unused)]
    pub fn apply_map<SB: Scheme>(self, f: &mut impl Transform<S, SB>) -> Node<SB> {
        match self {
            $(Node::$ident(i) => Node::$ident(f.$ident(i)),)*
        }
    }
}
impl<S: Knot> Frame<S> {
    #[allow(unused)]
    pub fn map<SB: Knot>(self, f: &mut impl Transform<S, SB>) -> Frame<SB> {
        match self {
            $(Frame::$ident(i) => Frame::$ident(i.map(f)),)*
        }
    }
}

#[allow(non_snake_case)]
trait Visit<S: Scheme> {
    $(fn $ident(&mut self, i: &mut S::$ident);)*
}

#[allow(unused_macros)]
macro_rules! visit {
    ($vis:vis fn $visit_name:ident ( $D ($arg:ident : $arg_ty:ty),* $D (,)? ) : $scheme:ty { $D ($tt:tt)* }) => {
        // TODO: also have generic arguments on the function itself
        #[allow(non_camel_case_types)]
        $vis struct $visit_name {
            $D ($arg : $arg_ty,)*
        }
        impl Visit<$scheme> for $visit_name {
            visit!(
                [ $($ident),* ]
                [ $D ($tt)* ]
                $visit_name, $scheme
            );
        }
        $vis fn $visit_name($D ($arg: $arg_ty,)* a: &mut Node<$scheme>) -> $visit_name {
            let mut i = $visit_name {
                $D ($arg,)*
            };
            a.apply_fold(&mut i);
            i
        }
    };
    $(
        ([ $ident $D (,)? $D ($rest:ident),* ] [ $ident {
            $D (pre = |$pre_self:ident, $pre_i:ident| $pre_impl:tt,)?
            $D (post = |$post_self:ident, $post_i:ident| $post_impl:tt,)?
        }, $D ($tt:tt)* ] $visit_name:ident, $scheme:ty) => {
            fn $ident(&mut self, i: &mut <$scheme as Scheme>::$ident) {
                $D (let i = {
                    let $pre_self = &mut self;
                    let mut $pre_i = i;
                    $pre_impl;
                    $pre_i
                };)?

                let i = <<$scheme as Knot>::$ident as $crate::ast::wrap::Wrapper>::unwrap_mut(i);
                i.fold(self);

                $D ({
                    let $post_self = self;
                    let $post_i = i;
                    $post_impl
                };)?
            }
            visit!(
                [ $D ($rest),* ]
                [ $D ($tt)* ]
                $visit_name, $scheme
            );
        };

        ([ $ident $D (,)? $D ($rest:ident),* ] [ $D ($tt:tt)* ] $visit_name:ident, $scheme:ty) => {
            fn $ident(&mut self, i: &mut <$scheme as Scheme>::$ident) {
                let i = <<$scheme as Knot>::$ident as $crate::ast::wrap::Wrapper>::unwrap_mut(i);
                i.fold(self);
            }
            visit!(
                [ $D ($rest),* ]
                [ $D ($tt)* ]
                $visit_name, $scheme
            );
        };
    )*
    ([] [] $visit_name:ident, $scheme:ty) => {};
}

impl<S: Scheme> Node<S> {
    #[allow(unused)]
    pub fn apply_fold(&mut self, f: &mut impl Visit<S>) {
        match self {
            $(Node::$ident(i) => f.$ident(i),)*
        }
    }
}
impl<S: Knot> Frame<S> {
    #[allow(unused)]
    pub fn fold(&mut self, f: &mut impl Visit<S>) {
        match self {
            $(Frame::$ident(i) => i.fold(f),)*
        }
    }
}

    };
}
