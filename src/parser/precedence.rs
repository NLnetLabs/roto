//! Precedence and associativity of operators in Roto
//!
//! This is based on work by Jana Dönszelmann, with explicit permission to use,
//! modify and distribute it under the BSD-3-Clause license.

use crate::ast::BinOp;
use std::cmp::Ordering;

/// Precedence of binary operators
///
/// The order of the variants of this enum is significant, because it defines
/// derived implementation of `PartialOrd`/`Ord`.
#[derive(Copy, Clone, Debug, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub enum Precedence {
    /// The precedence of logical disjunction and conjunction.
    Logical,

    /// The precedence of comparison operators.
    Comparison,

    /// The precedence of the pipe operator.
    Pipe,

    /// The precedence of addition and subtraction.
    AddSub,

    /// The precedence of multiplication and division.
    MulDiv,

    /// The precedence of exponentiation.
    Exp,
}

/// Associativity of binary operator.
#[derive(Copy, Clone, Debug, PartialEq, Eq, Hash)]
pub enum Associativity {
    /// Left associativity.
    ///
    /// `<x> o <y> o <z>` is parsed as `(<x> o <y>) o <z>`.
    Left,

    /// Right associativity.
    ///
    /// `<x> o <y> o <z>` is parsed as `<x> o (<y> o <z>)`.
    Right,

    /// Incompatible operators
    Not,
}

/// An operator that takes part in precedence parsing
///
/// The pipe is not a [`BinOp`], because its right side is a function name
/// instead of an expression.
#[derive(Copy, Clone, Debug, PartialEq, Eq)]
pub enum Operator {
    /// A binary operator.
    Bin(BinOp),

    /// The pipe operator `|>`.
    Pipe,
}

impl std::fmt::Display for Operator {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Bin(op) => std::fmt::Display::fmt(op, f),
            Self::Pipe => f.write_str("|>"),
        }
    }
}

impl Operator {
    fn precedence(&self) -> Precedence {
        match self {
            Self::Bin(BinOp::Or | BinOp::And) => Precedence::Logical,
            Self::Bin(
                BinOp::Eq
                | BinOp::Ne
                | BinOp::Lt
                | BinOp::Le
                | BinOp::Gt
                | BinOp::Ge,
            ) => Precedence::Comparison,
            Self::Bin(BinOp::Mul | BinOp::Div | BinOp::Mod) => {
                Precedence::MulDiv
            }
            Self::Bin(BinOp::Add | BinOp::Sub) => Precedence::AddSub,
            Self::Bin(BinOp::Exp) => Precedence::Exp,
            Self::Pipe => Precedence::Pipe,
        }
    }

    fn associativity(&self) -> Associativity {
        match self.precedence() {
            Precedence::AddSub
            | Precedence::MulDiv
            | Precedence::Logical
            | Precedence::Pipe => Associativity::Left,
            Precedence::Comparison => Associativity::Not,
            Precedence::Exp => Associativity::Right,
        }
    }

    /// Get the relative associativity between a pair of operators.
    ///
    /// If we have two operators in sequence, we need to know which one of the
    /// two binds stronger. That's what this function returns.
    ///
    /// For example:
    ///
    ///  - `a + b + c` is left associative: `(a + b) + c`
    ///  - `a * b + c` is left associative: `(a * b) + c`
    ///  - `a + b * c` is right associative: `a + (b * c)`
    ///
    pub fn relative_associativity(&self, other: &Self) -> Associativity {
        // Special case: we don't allow mixing `||` and `&&`.
        if let (Self::Bin(BinOp::Or), Self::Bin(BinOp::And))
        | (Self::Bin(BinOp::And), Self::Bin(BinOp::Or)) = (self, other)
        {
            return Associativity::Not;
        }

        // The right side of `|>` is a function name, so an operator
        // that binds tighter can't follow it.
        if let Self::Pipe = self
            && other.precedence() > Precedence::Pipe
        {
            return Associativity::Not;
        }

        match self.precedence().cmp(&other.precedence()) {
            Ordering::Less => Associativity::Right,
            Ordering::Greater => Associativity::Left,
            Ordering::Equal => self.associativity(),
        }
    }
}

#[cfg(all(test, not(miri)))]
mod tests {
    use crate::{
        ast::BinOp,
        parser::precedence::{Associativity, Operator},
    };

    fn f(a: BinOp, b: BinOp) -> Associativity {
        Operator::Bin(a).relative_associativity(&Operator::Bin(b))
    }

    #[test]
    fn assoc() {
        use Associativity::*;
        use BinOp::*;

        assert_eq!(f(Add, Add), Left);
        assert_eq!(f(Mul, Add), Left);
        assert_eq!(f(Add, Mul), Right);
        assert_eq!(f(And, Or), Not);
        assert_eq!(f(And, And), Left);
        assert_eq!(f(Or, Or), Left);
        assert_eq!(f(Eq, Eq), Not);
        assert_eq!(f(Exp, Exp), Right);
        assert_eq!(f(Exp, Mul), Left);
        assert_eq!(f(Mul, Exp), Right);
        assert_eq!(f(Exp, Add), Left);
        assert_eq!(f(Add, Exp), Right);
    }

    /// `prev` followed by `|>`, as in `a prev b |> f`
    fn before_pipe(prev: BinOp) -> Associativity {
        Operator::Bin(prev).relative_associativity(&Operator::Pipe)
    }

    /// `|>` followed by `next`, as in `a |> f next b`
    fn after_pipe(next: BinOp) -> Associativity {
        Operator::Pipe.relative_associativity(&Operator::Bin(next))
    }

    #[test]
    fn assoc_pipe() {
        use Associativity::*;
        use BinOp::*;

        // `a |> f |> g` is `(a |> f) |> g`
        assert_eq!(
            Operator::Pipe.relative_associativity(&Operator::Pipe),
            Left
        );

        // `a == b |> f` is `a == (b |> f)`
        assert_eq!(before_pipe(And), Right);
        assert_eq!(before_pipe(Or), Right);
        assert_eq!(before_pipe(Eq), Right);
        assert_eq!(before_pipe(Ne), Right);
        assert_eq!(before_pipe(Lt), Right);
        assert_eq!(before_pipe(Le), Right);
        assert_eq!(before_pipe(Gt), Right);
        assert_eq!(before_pipe(Ge), Right);

        // `a + b |> f` is `(a + b) |> f`
        assert_eq!(before_pipe(Add), Left);
        assert_eq!(before_pipe(Sub), Left);
        assert_eq!(before_pipe(Mul), Left);
        assert_eq!(before_pipe(Div), Left);
        assert_eq!(before_pipe(Mod), Left);
        assert_eq!(before_pipe(Exp), Left);

        // `a |> f == b` is `(a |> f) == b`
        assert_eq!(after_pipe(And), Left);
        assert_eq!(after_pipe(Or), Left);
        assert_eq!(after_pipe(Eq), Left);
        assert_eq!(after_pipe(Ne), Left);
        assert_eq!(after_pipe(Lt), Left);
        assert_eq!(after_pipe(Le), Left);
        assert_eq!(after_pipe(Gt), Left);
        assert_eq!(after_pipe(Ge), Left);

        // `a |> f + b` is rejected by the parser
        assert_eq!(after_pipe(Add), Not);
        assert_eq!(after_pipe(Sub), Not);
        assert_eq!(after_pipe(Mul), Not);
        assert_eq!(after_pipe(Div), Not);
        assert_eq!(after_pipe(Mod), Not);
        assert_eq!(after_pipe(Exp), Not);
    }
}
