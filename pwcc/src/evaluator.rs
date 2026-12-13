use miette::Diagnostic;
use thiserror::Error;

use pwcc_util::span::Span;

use crate::parser::BinaryOp;
use crate::parser::Constant;
use crate::parser::Exp;
use crate::parser::PostfixOp;
use crate::parser::PrefixOp;
use crate::parser::TypeState;
use crate::parser::UnaryOp;

#[derive(Error, Diagnostic, Debug)]
pub enum Error {
    #[error("variable cannot be used in a constant expression")]
    Variable(#[label("here")] Span),

    #[error("operator cannot be used in a constant expression")]
    InvalidOperator(#[label("here")] Span),

    #[error("function call cannot be used in a constant expression")]
    InvalidFunctionCall(#[label("here")] Span),
}

/// Evaluates a constant expression at compile-time. Returns an error describing why it cannot, if
/// applicable.
///
/// TODO: correct rounding mode based on type. This is why I'd like it to only operate on
/// `Exp<Typed>` (though I'll need to think of a structure that makes that possible)
pub fn evaluate<S: TypeState>(exp: &Exp<S>) -> Result<isize, Error> {
    match exp {
        Exp::Constant {
            constant,
            span: _span,
            ty: _ty,
        } => match constant {
            Constant::Int(i, _span) => Ok(*i),
            Constant::Long(l, _span) => Ok(*l),
        },
        Exp::Cast {
            target_ty: _target_ty,
            exp: _exp,
            span,
            ty: _ty,
        } => {
            // TODO: implement this
            Err(Error::InvalidOperator(*span))
        }
        Exp::Var {
            ident: _ident,
            span,
            ty: _ty,
        } => {
            // Eventually, these might be able to be resolved at compile time, but for now they are
            // not.
            Err(Error::Variable(*span))
        }
        Exp::Unary {
            op,
            exp,
            span,
            ty: _ty,
        } => {
            let v = evaluate(exp)?;
            match op {
                UnaryOp::Prefix(PrefixOp::Minus(_)) => Ok(-v),
                UnaryOp::Prefix(PrefixOp::BitNot(_)) => Ok(!v),
                UnaryOp::Prefix(PrefixOp::LogicNot(_)) => Ok((v == 0) as isize),
                UnaryOp::Prefix(PrefixOp::Increment(_) | PrefixOp::Decrement(_)) => {
                    Err(Error::InvalidOperator(*span))
                }
                UnaryOp::Postfix(PostfixOp::Increment(_) | PostfixOp::Decrement(_)) => {
                    Err(Error::InvalidOperator(*span))
                }
            }
        }
        Exp::Binary {
            lhs,
            op,
            rhs,
            span: _span,
            ty: _ty,
        } => {
            let l = evaluate(lhs)?;
            let r = evaluate(rhs)?;
            match op {
                BinaryOp::Plus(_) => Ok(l + r),
                BinaryOp::Minus(_) => Ok(l - r),
                BinaryOp::Times(_) => Ok(l * r),
                BinaryOp::Divide(_) => Ok(l / r),
                BinaryOp::Mod(_) => Ok(l % r),
                BinaryOp::LeftShift(_) => Ok(l << r),
                BinaryOp::RightShift(_) => Ok(l >> r),
                BinaryOp::BitAnd(_) => Ok(l & r),
                BinaryOp::BitOr(_) => Ok(l | r),
                BinaryOp::BitXor(_) => Ok(l ^ r),
                BinaryOp::LogicAnd(_) => Ok((l != 0 && r != 0) as isize),
                BinaryOp::LogicOr(_) => Ok((l != 0 || r != 0) as isize),
                BinaryOp::Equal(_) => Ok((l == r) as isize),
                BinaryOp::NotEqual(_) => Ok((l != r) as isize),
                BinaryOp::LessThan(_) => Ok((l < r) as isize),
                BinaryOp::LessThanEqual(_) => Ok((l <= r) as isize),
                BinaryOp::GreaterThan(_) => Ok((l > r) as isize),
                BinaryOp::GreaterThanEqual(_) => Ok((l >= r) as isize),
            }
        }
        Exp::Ternary {
            condition,
            true_case,
            false_case,
            span: _span,
            ty: _ty,
        } => {
            let c = evaluate(condition)?;
            let t = evaluate(true_case)?;
            let f = evaluate(false_case)?;
            Ok(if c != 0 { t } else { f })
        }
        Exp::Assignment { span, .. } => Err(Error::InvalidOperator(*span)),
        Exp::FunctionCall { span, .. } => Err(Error::InvalidFunctionCall(*span)),
    }
}
