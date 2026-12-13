use core::convert::From;
use std::collections::HashMap;

use crate::parser;
use crate::parser::Typed;
use crate::semantic::type_check;

mod display;
mod with_symbol_table;

pub use with_symbol_table::WithSymbolTable;

#[derive(Debug)]
pub struct Program {
    pub declarations: Vec<Declaration>,
}

impl Program {
    pub fn new(symbol_table: &type_check::SymbolTable, program: parser::Program<Typed>) -> Self {
        Self::from(WithSymbolTable {
            symbol_table,
            value: program,
        })
    }
}

impl From<WithSymbolTable<'_, parser::Program<Typed>>> for Program {
    fn from(v: WithSymbolTable<'_, parser::Program<Typed>>) -> Self {
        let WithSymbolTable {
            symbol_table,
            value: program,
        } = v;
        Self {
            declarations: program
                .declarations
                .into_iter()
                .filter_map(|decl| match decl {
                    parser::Declaration::Function(f) => Function::try_from(WithSymbolTable {
                        symbol_table,
                        value: f,
                    })
                    .ok(),
                    parser::Declaration::Var(_) => None,
                })
                .map(Declaration::Function)
                .chain(convert_symbols_to_tacky(symbol_table).map(Declaration::StaticVariable))
                .collect(),
        }
    }
}

#[derive(Debug, Clone)]
#[cfg_attr(test, derive(PartialEq))]
pub struct Identifier(pub String);

#[derive(Debug)]
pub enum Declaration {
    Function(Function),
    StaticVariable(StaticVariable),
}

#[derive(Debug)]
pub struct StaticVariable {
    pub name: Identifier,
    pub global: bool,
    pub initial_value: isize,
}

fn convert_symbols_to_tacky(
    symbol_table: &type_check::SymbolTable,
) -> impl Iterator<Item = StaticVariable> {
    symbol_table
        .into_iter()
        .filter_map(|(name, entry)| match &entry.ty {
            type_check::Type::Var(type_check::VarAttr::Static {
                initial_value,
                global,
            }) => match initial_value {
                type_check::VarInit::Initial(i) => Some(StaticVariable {
                    name: Identifier(name.clone()),
                    global: *global,
                    initial_value: *i,
                }),
                type_check::VarInit::Tentative => Some(StaticVariable {
                    name: Identifier(name.clone()),
                    global: *global,
                    initial_value: 0,
                }),
                type_check::VarInit::None => None,
            },
            type_check::Type::Var(type_check::VarAttr::Local) => None,
            type_check::Type::Function(_) => None,
        })
}

#[derive(Debug)]
pub struct Function {
    pub name: Identifier,
    pub global: bool,
    pub args: Vec<Temporary>,
    pub body: Instructions,
}

impl TryFrom<WithSymbolTable<'_, parser::FunctionDecl<Typed>>> for Function {
    type Error = ();
    fn try_from(v: WithSymbolTable<'_, parser::FunctionDecl<Typed>>) -> Result<Self, Self::Error> {
        let WithSymbolTable {
            symbol_table,
            value: function,
        } = v;

        let body = match function.body {
            block @ parser::FunctionBody::Defined(_) => block,
            parser::FunctionBody::Declared(_) => return Err(()),
        };

        let global = match symbol_table.get_symbol(&function.name.0) {
            Some(decl) => match &decl.ty {
                type_check::Type::Function(attrs) => attrs.global,
                type_check::Type::Var(_) => {
                    // Should have been caught by an earlier step
                    panic!("function is typed as var {:?}", function.name);
                }
            },
            None => {
                // Should have been caught by an earlier step
                panic!("missing symbol table entry for {:?}", function.name);
            }
        };

        let name = Identifier(function.name.0);
        let mut tf = TemporaryFactory::new(&name);
        let args = function
            .args
            .into_iter()
            .map(|arg| tf.var(&arg.name.0))
            .collect::<Vec<_>>();

        Ok(Self {
            body: Instructions::from_function(symbol_table, tf, body),
            global,
            name,
            args,
        })
    }
}

#[derive(Debug)]
pub struct Instructions(pub Vec<Instruction>);
#[derive(Debug)]
pub enum Instruction {
    Return {
        val: Val,
    },
    Unary {
        op: UnaryOp,
        src: Val,
        dst: Temporary,
    },
    Binary {
        op: BinaryOp,
        src1: Val,
        src2: Val,
        dst: Temporary,
    },
    Copy {
        src: Val,
        dst: Val,
    },
    Jump {
        target: Identifier,
    },
    JumpIfZero {
        condition: Temporary,
        target: Identifier,
    },
    JumpIfNotZero {
        condition: Temporary,
        target: Identifier,
    },
    Label(Identifier),
    Call {
        name: Identifier,
        args: Vec<Val>,
        dst: Temporary,
    },
}

#[derive(Debug)]
pub enum UnaryOp {
    Complement,
    Negate,
    Not,
}

#[derive(Debug)]
pub enum BinaryOp {
    Add,
    Subtract,
    Multiply,
    Divide,
    Remainder,
    BitAnd,
    BitXor,
    BitOr,
    BitLeftShift,
    BitRightShift,
    Equal,
    NotEqual,
    LessThan,
    LessThanEqual,
    GreaterThan,
    GreaterThanEqual,
}

#[derive(Debug, Clone)]
pub enum Val {
    Constant(isize),
    Var(Temporary),
    Data(Identifier),
}

#[derive(Debug, Clone, Copy, Default)]
pub struct Temporary(pub usize);

/// Context needed for emitting instructions
struct ChompContext<'s, 't> {
    symbol_table: &'s type_check::SymbolTable,
    instructions: Vec<Instruction>,
    tf: TemporaryFactory<'t>,
}

impl<'s, 't> ChompContext<'s, 't> {
    fn push(&mut self, i: Instruction) {
        self.instructions.push(i)
    }

    fn goto_label(&self, label: &str) -> Identifier {
        Identifier(format!("__{}.goto.{}", self.tf.parent, label))
    }

    fn break_label(&self, loop_label: &parser::LoopLabel) -> Identifier {
        Identifier(format!("__break.{}", loop_label.0))
    }

    fn continue_label(&self, loop_label: &parser::LoopLabel) -> Identifier {
        Identifier(format!("__continue.{}", loop_label.0))
    }

    fn case_label(&self, case_label: &str) -> Identifier {
        Identifier(format!("__case.{}", case_label))
    }

    fn is_static_var(&self, ident: &str) -> bool {
        matches!(
            self.symbol_table.get_symbol(ident),
            Some(type_check::Declaration {
                ty: type_check::Type::Var(type_check::VarAttr::Static { .. }),
                span: _,
            })
        )
    }

    fn var(&mut self, ident: &str) -> Val {
        if self.is_static_var(ident) {
            Val::Data(Identifier(ident.to_string()))
        } else {
            Val::Var(self.tf.var(ident))
        }
    }
}

/// Represents a type that can be used to emit instructions
trait Chompable {
    type Output;
    fn chomp<'s, 't>(self, ctx: &mut ChompContext<'s, 't>) -> Self::Output;
}

/// Makes a new temporary from the value
impl Chompable for Val {
    type Output = Temporary;
    fn chomp<'s, 't>(self, ctx: &mut ChompContext<'s, 't>) -> Self::Output {
        match self {
            Self::Var(t) => t,
            src @ (Val::Constant(_) | Val::Data(_)) => {
                let dst = ctx.tf.next_temp();
                ctx.push(Instruction::Copy {
                    src,
                    dst: Val::Var(dst),
                });
                dst
            }
        }
    }
}

impl Instructions {
    fn from_function(
        symbol_table: &type_check::SymbolTable,
        tf: TemporaryFactory,
        body: parser::FunctionBody<Typed>,
    ) -> Self {
        let instructions = Vec::<Instruction>::new();
        let mut ctx = ChompContext {
            symbol_table,
            instructions,
            tf,
        };
        body.chomp(&mut ctx);

        Self(ctx.instructions)
    }
}

impl<T> Chompable for Box<T>
where
    T: Chompable,
{
    type Output = T::Output;
    fn chomp<'s, 't>(self, ctx: &mut ChompContext<'s, 't>) -> Self::Output {
        (*self).chomp(ctx)
    }
}

impl<T> Chompable for Option<T>
where
    T: Chompable<Output = ()>,
{
    type Output = ();
    fn chomp<'s, 't>(self, ctx: &mut ChompContext<'s, 't>) -> Self::Output {
        self.map(|v| v.chomp(ctx)).unwrap_or_default()
    }
}

impl<T> Chompable for Vec<T>
where
    T: Chompable<Output = ()>,
{
    type Output = ();
    fn chomp<'s, 't>(self, ctx: &mut ChompContext<'s, 't>) -> Self::Output {
        for t in self {
            t.chomp(ctx);
        }
    }
}

impl Chompable for parser::BlockItem<Typed> {
    type Output = ();
    fn chomp<'s, 't>(self, ctx: &mut ChompContext<'s, 't>) -> Self::Output {
        use parser::BlockItem::*;
        match self {
            Declaration(decl) => decl.chomp(ctx),
            Statement(statement) => statement.chomp(ctx),
        }
    }
}

impl Chompable for parser::Declaration<Typed> {
    type Output = ();
    fn chomp<'s, 't>(self, ctx: &mut ChompContext<'s, 't>) -> Self::Output {
        use parser::Declaration::*;
        match self {
            Function(f) => f.body.chomp(ctx),
            Var(v) => v.chomp(ctx),
        }
    }
}

impl Chompable for parser::VarDecl<Typed> {
    type Output = ();
    fn chomp<'s, 't>(self, ctx: &mut ChompContext<'s, 't>) -> Self::Output {
        use parser::Initializer::*;
        match self.init {
            Declared(_) => {}
            Defined(expression, _) => {
                let ident = &self.name.0;
                if ctx.is_static_var(ident) {
                    // Don't initialize declarations with static storage
                    return;
                }
                let src = expression.chomp(ctx);
                let dst = ctx.var(ident);
                ctx.push(Instruction::Copy { src, dst });
            }
        }
    }
}

impl Chompable for parser::FunctionBody<Typed> {
    type Output = ();
    fn chomp<'s, 't>(self, ctx: &mut ChompContext<'s, 't>) -> Self::Output {
        use parser::FunctionBody::*;
        match self {
            Declared(_) => {}
            Defined(block) => {
                block.items.chomp(ctx);

                // See page 113; This will do nothing if the function is well-formed, and guarantees we
                // exit in case there is undefined behavior.
                ctx.push(Instruction::Return {
                    val: Val::Constant(0),
                });
            }
        }
    }
}

impl Chompable for parser::Statement<Typed> {
    type Output = ();
    fn chomp<'s, 't>(self, ctx: &mut ChompContext<'s, 't>) -> Self::Output {
        use parser::Statement::*;
        match self {
            NullStmt(_) => {}
            Block(block) => block.items.chomp(ctx),
            ReturnStmt(return_statement) => {
                let val = return_statement.exp.chomp(ctx);
                ctx.push(Instruction::Return { val });
            }
            ExpressionStmt(expression_stmt) => {
                let _ = expression_stmt.exp.chomp(ctx);
            }
            LabelStmt(label_stmt) => {
                let parser::LabelStmt {
                    label,
                    stmt,
                    span: _span,
                } = *label_stmt;
                match label {
                    parser::Label::Raw(parser::RawLabel { label, span: _span }) => {
                        ctx.push(Instruction::Label(ctx.goto_label(&label.0)));
                    }
                    parser::Label::Case(case_label) => match case_label {
                        parser::CaseLabel::Labeled(label, _) => {
                            ctx.push(Instruction::Label(ctx.case_label(&label)));
                        }
                        otherwise => panic!("encountered unprocessed case label {otherwise:?}"),
                    },
                };
                stmt.chomp(ctx);
            }
            GotoStmt(goto_stmt) => {
                ctx.push(Instruction::Jump {
                    target: ctx.goto_label(&goto_stmt.label.0),
                });
            }
            IfStmt(if_stmt) if if_stmt.body_false.is_none() => {
                let parser::IfStmt {
                    guard,
                    body_true,
                    body_false: _,
                    span: _span,
                } = *if_stmt;
                let condition = guard.chomp(ctx).chomp(ctx);
                let end = ctx.tf.next_label("end");
                ctx.push(Instruction::JumpIfZero {
                    condition,
                    target: end.clone(),
                });
                body_true.chomp(ctx);
                ctx.push(Instruction::Label(end));
            }
            IfStmt(if_stmt) => {
                let parser::IfStmt {
                    guard,
                    body_true,
                    body_false,
                    span: _span,
                } = *if_stmt;
                let condition = guard.chomp(ctx).chomp(ctx);
                let else_label = ctx.tf.next_label("else");
                let end = ctx.tf.next_label("end");
                ctx.push(Instruction::JumpIfZero {
                    condition,
                    target: else_label.clone(),
                });
                body_true.chomp(ctx);
                ctx.push(Instruction::Jump {
                    target: end.clone(),
                });
                ctx.push(Instruction::Label(else_label));
                body_false.unwrap().chomp(ctx);
                ctx.push(Instruction::Label(end));
            }
            SwitchStmt(switch_stmt) => {
                let break_label = ctx.break_label(
                    switch_stmt
                        .label
                        .as_ref()
                        .expect("switch statement without loop label"),
                );
                let lhs = switch_stmt.case.chomp(ctx).chomp(ctx);

                let mut labels = switch_stmt.ctx.expect("switch satement without context").0;
                let default_case = labels.remove(&None);

                // Check all the present cases, in order
                for (check, label) in labels {
                    if let Some(rhs) = check {
                        let condition = ctx.tf.next_temp();
                        ctx.push(Instruction::Binary {
                            src1: Val::Var(lhs),
                            op: BinaryOp::Equal,
                            src2: Val::Constant(rhs),
                            dst: condition,
                        });
                        ctx.push(Instruction::JumpIfNotZero {
                            condition,
                            target: ctx.case_label(&label.0),
                        });
                    }
                }

                // Then, emit the default case, if present
                match default_case {
                    Some(label) => ctx.push(Instruction::Jump {
                        target: ctx.case_label(&label.0),
                    }),
                    // Otherwise, jump immediately to the end.
                    None => ctx.push(Instruction::Jump {
                        target: break_label.clone(),
                    }),
                };

                switch_stmt.body.chomp(ctx);

                ctx.push(Instruction::Label(break_label));
            }
            BreakStmt(break_stmt) => {
                ctx.push(Instruction::Jump {
                    target: ctx.break_label(
                        break_stmt
                            .label
                            .as_ref()
                            .expect("break statement did not have loop label"),
                    ),
                });
            }
            ContinueStmt(continue_stmt) => {
                ctx.push(Instruction::Jump {
                    target: ctx.continue_label(
                        continue_stmt
                            .label
                            .as_ref()
                            .expect("continue statement did not have loop label"),
                    ),
                });
            }
            DoWhileStmt(do_while_stmt) => {
                let loop_label = do_while_stmt
                    .label
                    .as_ref()
                    .expect("do while statement did not have loop label");
                let start = ctx.tf.next_label("start");
                ctx.push(Instruction::Label(start.clone()));
                do_while_stmt.body.chomp(ctx);
                ctx.push(Instruction::Label(ctx.continue_label(loop_label)));
                let condition = do_while_stmt.guard.chomp(ctx).chomp(ctx);
                ctx.push(Instruction::JumpIfNotZero {
                    condition,
                    target: start,
                });
                ctx.push(Instruction::Label(ctx.break_label(loop_label)));
            }
            WhileStmt(while_stmt) => {
                let loop_label = while_stmt
                    .label
                    .as_ref()
                    .expect("while statement did not have loop label");
                let continue_label = ctx.continue_label(loop_label);
                let break_label = ctx.break_label(loop_label);
                ctx.push(Instruction::Label(continue_label.clone()));
                let condition = while_stmt.guard.chomp(ctx).chomp(ctx);
                ctx.push(Instruction::JumpIfZero {
                    condition,
                    target: break_label.clone(),
                });
                while_stmt.body.chomp(ctx);
                ctx.push(Instruction::Jump {
                    target: continue_label,
                });
                ctx.push(Instruction::Label(break_label));
            }
            ForStmt(for_stmt) => {
                match for_stmt.init {
                    parser::ForInit::Decl(decl) => decl.chomp(ctx),
                    parser::ForInit::Exp(maybe_exp) => {
                        maybe_exp.map(|exp| exp.chomp(ctx));
                    }
                };
                let start = ctx.tf.next_label("start");
                let loop_label = for_stmt
                    .label
                    .as_ref()
                    .expect("for statement did not have loop label");
                let continue_label = ctx.continue_label(loop_label);
                let break_label = ctx.break_label(loop_label);
                ctx.push(Instruction::Label(start.clone()));
                if let Some(guard) = for_stmt.exp1 {
                    let condition = guard.chomp(ctx).chomp(ctx);
                    ctx.push(Instruction::JumpIfZero {
                        condition,
                        target: break_label.clone(),
                    });
                }
                for_stmt.body.chomp(ctx);
                ctx.push(Instruction::Label(continue_label));
                if let Some(post) = for_stmt.exp2 {
                    post.chomp(ctx);
                }
                ctx.push(Instruction::Jump { target: start });
                ctx.push(Instruction::Label(break_label));
            }
        }
    }
}

/// Takes in an expression, list of instructions, and the next temporary available, and returns the
/// final value of the expression.
impl Chompable for parser::Exp<Typed> {
    type Output = Val;
    fn chomp<'s, 't>(self, ctx: &mut ChompContext<'s, 't>) -> Self::Output {
        use Instruction::*;
        match self {
            parser::Exp::Constant {
                constant,
                span: _span,
                ty: _ty,
            } => Val::Constant(constant.to_isize()),
            parser::Exp::Cast {
                target_ty: _target_ty,
                exp: _exp,
                span: _span,
                ty: _ty,
            } => todo!(),
            parser::Exp::Unary {
                op:
                    parser::UnaryOp::Prefix(
                        op @ (parser::PrefixOp::Minus(_)
                        | parser::PrefixOp::BitNot(_)
                        | parser::PrefixOp::LogicNot(_)),
                    ),
                exp,
                span: _span,
                ty: _ty,
            } => {
                let src = exp.chomp(ctx);
                let dst = ctx.tf.next_temp();
                use parser::PrefixOp::*;
                let op = match op {
                    Minus(_) => UnaryOp::Negate,
                    BitNot(_) => UnaryOp::Complement,
                    LogicNot(_) => UnaryOp::Not,
                    _ => unreachable!(),
                };
                ctx.push(Unary { op, src, dst });

                Val::Var(dst)
            }
            parser::Exp::Unary {
                op:
                    parser::UnaryOp::Prefix(
                        op @ (parser::PrefixOp::Increment(_) | parser::PrefixOp::Decrement(_)),
                    ),
                exp,
                span: _span,
                ty: _ty,
            } => match *exp {
                parser::Exp::Var { ident, .. } => {
                    let src = ctx.var(&ident);
                    let tmp = ctx.tf.next_temp();

                    use parser::PrefixOp::*;
                    ctx.push(Binary {
                        src1: src.clone(),
                        op: match op {
                            Increment(_) => BinaryOp::Add,
                            Decrement(_) => BinaryOp::Subtract,
                            _ => unreachable!(),
                        },
                        src2: Val::Constant(1),
                        dst: tmp,
                    });

                    match src {
                        dst @ (Val::Data(_) | Val::Var(_)) => {
                            // Persist change to data
                            ctx.push(Copy {
                                src: Val::Var(tmp),
                                dst,
                            });
                        }
                        // Shouldn't happen, but just in case, don't emit an invalid move.
                        Val::Constant(_) => {}
                    }

                    Val::Var(tmp)
                }
                ref otherwise => {
                    panic!("building tacky: got {op:?} on expression {otherwise:?}")
                }
            },
            parser::Exp::Unary {
                op: parser::UnaryOp::Postfix(op),
                exp,
                span: _span,
                ty: _ty,
            } => match *exp {
                parser::Exp::Var { ident, .. } => {
                    let src = ctx.var(&ident);
                    let tmp1 = ctx.tf.next_temp();

                    ctx.push(Copy {
                        src: src.clone(),
                        dst: Val::Var(tmp1),
                    });

                    let tmp2 = ctx.tf.next_temp();
                    use parser::PostfixOp::*;
                    ctx.push(Binary {
                        src1: src.clone(),
                        op: match op {
                            Increment(_) => BinaryOp::Add,
                            Decrement(_) => BinaryOp::Subtract,
                        },
                        src2: Val::Constant(1),
                        dst: tmp2,
                    });

                    match src {
                        dst @ (Val::Data(_) | Val::Var(_)) => {
                            // Persist change to data
                            ctx.push(Copy {
                                src: Val::Var(tmp2),
                                dst,
                            });
                        }
                        // Shouldn't happen, but just in case, don't emit an invalid move.
                        Val::Constant(_) => {}
                    }

                    Val::Var(tmp1)
                }
                ref otherwise => {
                    panic!("building tacky: got {op:?} on expression {otherwise:?}")
                }
            },
            parser::Exp::Binary {
                lhs,
                op: op @ (parser::BinaryOp::LogicAnd(_) | parser::BinaryOp::LogicOr(_)),
                rhs,
                span: _span,
                ty: _ty,
            } => {
                let is_and = matches!(op, parser::BinaryOp::LogicAnd(_));

                let shortcut_label = ctx.tf.next_label(if is_and { "false" } else { "true" });

                let src1 = lhs.chomp(ctx).chomp(ctx);
                ctx.push(if is_and {
                    JumpIfZero {
                        condition: src1,
                        target: shortcut_label.clone(),
                    }
                } else {
                    JumpIfNotZero {
                        condition: src1,
                        target: shortcut_label.clone(),
                    }
                });

                let src2 = rhs.chomp(ctx).chomp(ctx);
                ctx.push(if is_and {
                    JumpIfZero {
                        condition: src2,
                        target: shortcut_label.clone(),
                    }
                } else {
                    JumpIfNotZero {
                        condition: src2,
                        target: shortcut_label.clone(),
                    }
                });

                let dst = ctx.tf.next_temp();
                let end_label = ctx.tf.next_label("end");
                ctx.instructions.extend([
                    Copy {
                        src: Val::Constant(if is_and { 1 } else { 0 }),
                        dst: Val::Var(dst),
                    },
                    Jump {
                        target: end_label.clone(),
                    },
                    Label(shortcut_label),
                    Copy {
                        src: Val::Constant(if is_and { 0 } else { 1 }),
                        dst: Val::Var(dst),
                    },
                    Label(end_label),
                ]);

                Val::Var(dst)
            }
            parser::Exp::Binary {
                lhs,
                op,
                rhs,
                span: _span,
                ty: _ty,
            } => {
                let src1 = lhs.chomp(ctx);
                let src2 = rhs.chomp(ctx);
                let dst = ctx.tf.next_temp();
                use parser::BinaryOp::*;
                let op = match op {
                    BitAnd(_) => BinaryOp::BitAnd,
                    BitOr(_) => BinaryOp::BitOr,
                    BitXor(_) => BinaryOp::BitXor,
                    Divide(_) => BinaryOp::Divide,
                    Equal(_) => BinaryOp::Equal,
                    GreaterThan(_) => BinaryOp::GreaterThan,
                    GreaterThanEqual(_) => BinaryOp::GreaterThanEqual,
                    LeftShift(_) => BinaryOp::BitLeftShift,
                    LessThan(_) => BinaryOp::LessThan,
                    LessThanEqual(_) => BinaryOp::LessThanEqual,
                    LogicAnd(_) => unreachable!(),
                    LogicOr(_) => unreachable!(),
                    Minus(_) => BinaryOp::Subtract,
                    Mod(_) => BinaryOp::Remainder,
                    NotEqual(_) => BinaryOp::NotEqual,
                    Plus(_) => BinaryOp::Add,
                    RightShift(_) => BinaryOp::BitRightShift,
                    Times(_) => BinaryOp::Multiply,
                };
                ctx.push(Binary {
                    op,
                    src1,
                    src2,
                    dst,
                });

                Val::Var(dst)
            }
            parser::Exp::Var {
                ident,
                span: _span,
                ty: _ty,
            } => ctx.var(&ident),
            parser::Exp::Assignment {
                lhs,
                op,
                rhs,
                span,
                ty,
            } => match *lhs {
                parser::Exp::Var { ref ident, .. } => {
                    let dst = ctx.var(ident);
                    // Just `dst` again, but written in a way that I'm not tempted to impl Clone
                    let dst2 = ctx.var(ident);

                    let rhs = match op {
                        parser::AssignmentOp::Equal(_) => *rhs,
                        otherwise => parser::Exp::Binary {
                            lhs,
                            op: otherwise
                                .to_binary_op()
                                .expect("to convert AssignmentOp to BinaryOp"),
                            rhs,
                            span,
                            ty,
                        },
                    };
                    let src = rhs.chomp(ctx);
                    ctx.push(Copy { src, dst });
                    dst2
                }
                ref otherwise => panic!("building tacky: got unexpected lhs: {otherwise:?}"),
            },
            parser::Exp::Ternary {
                condition,
                true_case,
                false_case,
                span: _span,
                ty: _ty,
            } => {
                let condition = condition.chomp(ctx).chomp(ctx);
                let result = ctx.tf.next_temp();
                let else_label = ctx.tf.next_label("else");
                let end = ctx.tf.next_label("end");

                ctx.push(JumpIfZero {
                    condition,
                    target: else_label.clone(),
                });
                let true_val = true_case.chomp(ctx);
                ctx.push(Copy {
                    src: true_val,
                    dst: Val::Var(result),
                });
                ctx.push(Jump {
                    target: end.clone(),
                });
                ctx.push(Label(else_label));
                let false_val = false_case.chomp(ctx);
                ctx.push(Copy {
                    src: false_val,
                    dst: Val::Var(result),
                });
                ctx.push(Label(end));

                Val::Var(result)
            }
            parser::Exp::FunctionCall {
                ident,
                args,
                span: _span,
                ty: _ty,
            } => {
                let vals = args
                    .0
                    .into_iter()
                    .map(|arg| arg.chomp(ctx))
                    .collect::<Vec<_>>();
                let dst = ctx.tf.next_temp();
                ctx.push(Call {
                    name: Identifier(ident.0),
                    args: vals,
                    dst,
                });

                Val::Var(dst)
            }
        }
    }
}

pub struct TemporaryFactory<'a> {
    parent: &'a Identifier,
    tmp_i: usize,
    label_i: usize,

    // TODO: re-evaluate whether this is a good choice, or if we really should just go for stringly-typed temporaries after all.
    ident_to_i: HashMap<String, Temporary>,
}
impl<'a> TemporaryFactory<'a> {
    pub fn new(parent: &'a Identifier) -> Self {
        Self {
            parent,
            tmp_i: 0,
            label_i: 0,
            ident_to_i: HashMap::new(),
        }
    }

    pub fn next_temp(&mut self) -> Temporary {
        let out = Temporary(self.tmp_i);
        self.tmp_i += 1;
        out
    }

    pub fn next_label(&mut self, kind: &str) -> Identifier {
        let out = format!("__{}.{}{}", self.parent.0, kind, self.label_i);
        self.label_i += 1;
        Identifier(out)
    }

    pub fn var(&mut self, ident: &str) -> Temporary {
        if let Some(existing) = self.ident_to_i.get(ident) {
            return *existing;
        }

        let out = self.next_temp();
        self.ident_to_i.insert(ident.to_string(), out);
        out
    }
}
