use std::{net::IpAddr, ops::Range};

use inetnum::asn::Asn;

use crate::{
    ast::{
        BinOp, Block, CompoundAssign, CompoundAssignOp, Expr, FStringPart,
        FloatType, Identifier, ImportPath, IntType, Literal, Match, MatchArm,
        Path, Pattern, Pipe, Record, RecordField, RecordFieldType,
        RecordType, ReturnKind, Stmt, TypeExpr,
    },
    parser::{
        ParseError,
        error::Hint,
        meta::MetaId,
        precedence::{Associativity, Operator},
    },
};

use super::{
    ParseResult, Parser,
    error::ParseErrorKind,
    meta::{Meta, Span},
    token::{FStringToken, Keyword, Token},
};

/// Contextual restrictions on the expression parsing
///
/// This is used to resolve ambiguities in the grammar.
#[derive(Clone, Copy)]
struct Restrictions {
    forbid_records: bool,
}

/// # Parsing value expressions
impl Parser<'_, '_> {
    /// Parse a block expression
    ///
    /// ```ebnf
    /// Block      ::= '{' Stmt* Expr? '}'
    /// Stmt       ::= ImportStmt | LetStmt ';' | ExprStmt | IfStmt | MatchStmt
    /// ImportStmt ::= 'import' Path ';'
    /// LetStmt    ::= 'let' Identifier (':' TypeExpr)? '=' Expr
    /// ExprStmt   ::= Expr ';'
    /// IfStmt     ::= If ';'?
    /// MatchStmt  ::= Match ';'?
    /// ```
    pub fn block(&mut self) -> ParseResult<Meta<Block>> {
        let start = self.take(Token::CurlyLeft)?;

        let mut stmts = Vec::new();

        loop {
            if self.peek_is(Token::CurlyRight) {
                let end = self.take(Token::CurlyRight)?;
                return Ok(self
                    .spans
                    .add(start.merge(end), Block { stmts, last: None }));
            }

            if self.peek_is(Token::Keyword(Keyword::Import)) {
                let paths = self.import()?;
                self.semicolon(paths.id)?;
                let span = self.get_span(&paths);
                stmts.push(self.spans.add(span, Stmt::Import(paths)));
            } else if self.peek_is(Token::Keyword(Keyword::Let)) {
                let stmt = self.let_stmt()?;
                self.semicolon(stmt.id)?;
                stmts.push(stmt)
            }
            // Edge case: if and match don't have to end in a semicolon
            // but if they appear at the end, they are the last
            // expression. This is what Rust does too and while it looks
            // hacky, it works really well in practice.
            else if self.peek_is(Token::Keyword(Keyword::If)) {
                let expr = self.if_else()?;
                if self.peek_is(Token::CurlyRight) {
                    let end = self.take(Token::CurlyRight)?;
                    let span = start.merge(end);
                    return Ok(self.spans.add(
                        span,
                        Block {
                            stmts,
                            last: Some(Box::new(expr)),
                        },
                    ));
                }

                let stmt = Meta {
                    id: expr.id,
                    node: Stmt::Expr(expr),
                };
                stmts.push(stmt);

                // Semicolon is allowed but not mandatory after if
                self.next_is(Token::SemiColon);
            } else if self.peek_is(Token::Keyword(Keyword::Match)) {
                let expr = self.match_expr()?;
                if self.peek_is(Token::CurlyRight) {
                    let end = self.take(Token::CurlyRight)?;
                    let span = start.merge(end);
                    return Ok(self.spans.add(
                        span,
                        Block {
                            stmts,
                            last: Some(Box::new(expr)),
                        },
                    ));
                }
                let stmt = Meta {
                    id: expr.id,
                    node: Stmt::Expr(expr),
                };
                stmts.push(stmt);

                // Semicolon is allowed but not mandatory after match
                self.next_is(Token::SemiColon);
            } else if self.peek_is(Token::Keyword(Keyword::While)) {
                let expr = self.while_expr()?;
                if self.peek_is(Token::CurlyRight) {
                    let end = self.take(Token::CurlyRight)?;
                    let span = start.merge(end);
                    return Ok(self.spans.add(
                        span,
                        Block {
                            stmts,
                            last: Some(Box::new(expr)),
                        },
                    ));
                }
                let stmt = Meta {
                    id: expr.id,
                    node: Stmt::Expr(expr),
                };
                stmts.push(stmt);

                // Semicolon is allowed but not mandatory after while
                self.next_is(Token::SemiColon);
            } else if self.peek_is(Token::Keyword(Keyword::For)) {
                let expr = self.for_expr()?;
                if self.peek_is(Token::CurlyRight) {
                    let end = self.take(Token::CurlyRight)?;
                    let span = start.merge(end);
                    return Ok(self.spans.add(
                        span,
                        Block {
                            stmts,
                            last: Some(Box::new(expr)),
                        },
                    ));
                }
                let stmt = Meta {
                    id: expr.id,
                    node: Stmt::Expr(expr),
                };
                stmts.push(stmt);

                // Semicolon is allowed but not mandatory after while
                self.next_is(Token::SemiColon);
            } else {
                let expr = self.expr()?;

                if self.peek_is(Token::CurlyRight) {
                    let end = self.take(Token::CurlyRight)?;
                    let span = start.merge(end);
                    return Ok(self.spans.add(
                        span,
                        Block {
                            stmts,
                            last: Some(Box::new(expr)),
                        },
                    ));
                } else {
                    self.semicolon(expr.id)?;
                    let stmt = Meta {
                        id: expr.id,
                        node: Stmt::Expr(expr),
                    };
                    stmts.push(stmt);
                }
            };
        }
    }

    /// Parse a semicolon and insert a hint if that fails.
    pub(super) fn semicolon(&mut self, prev: MetaId) -> ParseResult<()> {
        if let Err(mut e) = self.take(Token::SemiColon) {
            let mut span = self.spans.get(prev);
            span.start = span.end;
            e.hints.push(Hint {
                location: span,
                text: "hint: add `;` here".into(),
            });
            return Err(e);
        }
        Ok(())
    }

    /// Parse a `let` statement
    ///
    /// ```ebnf
    /// LetStmt ::= 'let' Identifier (':' TypeExpr)? '=' Expr
    /// ```
    pub(super) fn let_stmt(&mut self) -> ParseResult<Meta<Stmt>> {
        let start = self.take(Token::Keyword(Keyword::Let))?;
        let identifier = self.identifier()?;
        let ty = if self.peek_is(Token::Colon) {
            self.take(Token::Colon)?;
            Some(self.type_expr()?)
        } else {
            None
        };
        self.take(Token::Eq)?;
        let expr = self.expr()?;
        let span = start.merge(self.spans.get(&expr));
        Ok(self.spans.add(span, Stmt::Let(identifier, ty, expr)))
    }

    /// Parse an expression while allowing record literals
    ///
    /// ```ebnf
    /// Expr ::= LogicalExpr
    /// ```
    pub fn expr(&mut self) -> ParseResult<Meta<Expr>> {
        self.expr_inner(Restrictions {
            forbid_records: false,
        })
    }

    /// Parse an expression without allowing record literals
    ///
    /// ```ebnf
    /// Expr ::= LogicalExpr
    /// ```
    fn expr_no_records(&mut self) -> ParseResult<Meta<Expr>> {
        self.expr_inner(Restrictions {
            forbid_records: true,
        })
    }

    fn expr_inner(&mut self, r: Restrictions) -> ParseResult<Meta<Expr>> {
        self.assign_expr(r)
    }

    /// Parse an assignment expression
    fn assign_expr(&mut self, r: Restrictions) -> ParseResult<Meta<Expr>> {
        let left = self.binop_expr(None, r)?;
        if self.next_is(Token::Eq) {
            let Expr::Path(path) = &*left else {
                return Err(ParseError::custom(
                    "left-hand side of an assignment must be a single identifier",
                    "cannot assign to this expression",
                    self.get_span(&left),
                ).into());
            };
            let right = self.binop_expr(None, r)?;
            let span = self.merge_spans(&left, &right);
            Ok(self
                .spans
                .add(span, Expr::Assign(path.clone(), Box::new(right))))
        } else if self.peek_is(Token::PlusEq) {
            let (_, span) = self.next()?;
            let op = self.spans.add(span, CompoundAssignOp::Add);
            self.compound_assign_expr(left, op, r)
        } else if self.peek_is(Token::MinusEq) {
            let (_, span) = self.next()?;
            let op = self.spans.add(span, CompoundAssignOp::Sub);
            self.compound_assign_expr(left, op, r)
        } else if self.peek_is(Token::StarEq) {
            let (_, span) = self.next()?;
            let op = self.spans.add(span, CompoundAssignOp::Mul);
            self.compound_assign_expr(left, op, r)
        } else if self.peek_is(Token::SlashEq) {
            let (_, span) = self.next()?;
            let op = self.spans.add(span, CompoundAssignOp::Div);
            self.compound_assign_expr(left, op, r)
        } else if self.peek_is(Token::PercentEq) {
            let (_, span) = self.next()?;
            let op = self.spans.add(span, CompoundAssignOp::Mod);
            self.compound_assign_expr(left, op, r)
        } else {
            Ok(left)
        }
    }

    fn compound_assign_expr(
        &mut self,
        left: Meta<Expr>,
        op: Meta<CompoundAssignOp>,
        r: Restrictions,
    ) -> ParseResult<Meta<Expr>> {
        let right = self.binop_expr(None, r)?;
        let span = self.merge_spans(&left, &right);

        let Expr::Path(path) = left.node else {
            return Err(ParseError::custom(
                "left-hand side of an assignment must be a single identifier",
                "cannot assign to this expression",
                self.get_span(&left),
            )
            .into());
        };

        // Generate an ID for the hidden binary operation
        let binop_id = self.add_span(span, ()).id;

        Ok(self.spans.add(
            span,
            Expr::CompoundAssign(CompoundAssign {
                binop_id,
                path_expr_id: left.id,
                path,
                op,
                expr: Box::new(right),
            }),
        ))
    }

    /// Parse a binary expression
    ///
    /// This uses a Pratt parsing-like technique to handle precedence. The
    /// main improvement is that this can handle "incompatible" operators. That
    /// is, operators that we don't allow to appear within the same expression
    /// without parentheses to determine the precedence. We use that in 2 cases:
    ///
    ///  - Comparison operators are not allowed to be chained.
    ///  - `&&` and `||` cannot be mixed in the same expression.
    ///
    ///  Pipe operator. The right side of `|>` is a function name and not an
    ///  expression, operator with a higher precedence can't follow it.
    ///
    /// Otherwise, this is pretty standard precedence parsing.
    ///
    /// We pass in the previous operator that we parsed to this function. This
    /// effectively puts an lower bound on the precedence of operators that we
    /// are allowed to parse. For example, if `prev` is `+` then we are allowed
    /// to parse `*` but not `&&`, because `*` has higher precedence and `&&`
    /// has lower precedence.
    ///
    /// If we are not allowed to parse an binary operator, that means that
    /// our caller (or its caller, etc.) will parse that operator instead.
    ///
    /// See the [`super::precedence`] module for more information.
    fn binop_expr(
        &mut self,
        prev: Option<Operator>,
        r: Restrictions,
    ) -> ParseResult<Meta<Expr>> {
        let mut lhs = self.negation(r)?;

        // Parsing left associative trees is done by this loop. If we delete
        // it, we can't parse left associative trees anymore.
        while let Some(operator) = self.peek_operator() {
            // If there's no previous operator, we always continue parsing.
            if let Some(prev) = prev {
                let associativity = prev.relative_associativity(&operator);
                match associativity {
                    // The next operator is either
                    //  - a higher precedence, or
                    //  - the same precedence and right associative
                    // So we should recurse down.
                    Associativity::Right => {}

                    // The next operator is either
                    //  - a lower precedence, or
                    //  - the same precedence and left associative.
                    // So we should let our caller handle it.
                    Associativity::Left => break,

                    // We got a pair of incompatible operators.
                    Associativity::Not => {
                        // Get the span of the binary operator
                        let (_, span) = self.next()?;
                        let op = operator;
                        return Err(
                            ParseError::custom(
                                format!("`{op}` cannot be chained with `{prev}`"),
                                format!("cannot be chained with `{prev}`"),
                                span,
                            )
                            .with_note("Try to disambiguate the expression with parentheses.")
                            .into()
                        );
                    }
                };
            };

            // Parse the operator we previously peeked
            let (_, span) = self.next()?;

            match operator {
                Operator::Bin(op) => {
                    let op = self.spans.add(span, op);
                    let rhs = self.binop_expr(Some(operator), r)?;
                    let span = self.spans.merge(&lhs, &rhs);
                    lhs = self.spans.add(
                        span,
                        Expr::BinOp(Box::new(lhs), op, Box::new(rhs)),
                    );
                }
                Operator::Pipe => {
                    let op_id = self.add_span(span, ()).id;

                    if !self.peek_is_path_start() {
                        let (tok, span) = self.next()?;
                        return Err(ParseError::expected(
                            "a function name after `|>`",
                            tok,
                            span,
                        )
                        .with_note("`x |> f(y)` calls `f(x, y)`")
                        .into());
                    }
                    let function = self.path()?;

                    let args = if self.peek_is(Token::RoundLeft) {
                        Some(self.args()?)
                    } else {
                        None
                    };

                    let span = match &args {
                        Some(args) => self.merge_spans(&lhs, args),
                        None => self.merge_spans(&lhs, &function),
                    };

                    let pipe = self.spans.add(
                        span,
                        Expr::Pipe(Pipe {
                            input: Box::new(lhs),
                            op_id,
                            function,
                            args,
                        }),
                    );

                    lhs = self.postfix(pipe)?;

                    if let Some(next) = self.peek_operator()
                        && Operator::Pipe.relative_associativity(&next)
                            == Associativity::Not
                    {
                        let (_, span) = self.next()?;
                        return Err(ParseError::custom(
                            format!("`{next}` cannot follow `|>` without parentheses"),
                            "cannot follow `|>`",
                            span,
                        )
                        .with_note(format!("Wrap the pipe in parentheses, like `(a |> f) {next} b`."))
                        .into());
                    }
                }
            }
        }

        Ok(lhs)
    }

    fn peek_operator(&mut self) -> Option<Operator> {
        let op = match self.peek()? {
            Token::AmpAmp => BinOp::And,
            Token::PipePipe => BinOp::Or,
            Token::EqEq => BinOp::Eq,
            Token::BangEq => BinOp::Ne,
            Token::AngleLeftEq => BinOp::Le,
            Token::AngleRightEq => BinOp::Ge,
            Token::AngleLeft => BinOp::Lt,
            Token::AngleRight => BinOp::Gt,
            Token::Plus => BinOp::Add,
            Token::Hyphen => BinOp::Sub,
            Token::Star => BinOp::Mul,
            Token::StarStar => BinOp::Exp,
            Token::Slash => BinOp::Div,
            Token::Percent => BinOp::Mod,
            Token::PipeAngleRight => return Some(Operator::Pipe),
            _ => return None,
        };
        Some(Operator::Bin(op))
    }

    /// Parse a negation expression
    ///
    /// ```ebnf
    /// Negation ::= ('!' | '-')* Access
    /// ```
    fn negation(&mut self, r: Restrictions) -> ParseResult<Meta<Expr>> {
        if self.peek_is(Token::Bang) {
            let span = self.take(Token::Bang)?;
            let expr = self.negation(r)?;
            let span = span.merge(self.get_span(&expr));
            Ok(self.spans.add(span, Expr::Not(Box::new(expr))))
        } else if self.peek_is(Token::Hyphen) {
            let span = self.take(Token::Hyphen)?;
            let expr = self.negation(r)?;
            let span = span.merge(self.get_span(&expr));
            Ok(self.spans.add(span, Expr::Negate(Box::new(expr))))
        } else {
            self.access(r)
        }
    }

    /// Parse an access expression
    ///
    /// ```ebnf
    /// Access ::= Atom Postfix
    /// ```
    fn access(&mut self, r: Restrictions) -> ParseResult<Meta<Expr>> {
        let expr = self.atom(r)?;
        self.postfix(expr)
    }

    /// Parse the postfix operators that follow an expression
    ///
    /// It takes an expression that is already parsed instead
    /// of parsing an atom itself.
    ///
    /// ```ebnf
    /// Postfix ::= ('?' | Args | '.' Identifier)*
    /// ```
    fn postfix(&mut self, mut expr: Meta<Expr>) -> ParseResult<Meta<Expr>> {
        loop {
            if self.peek_is(Token::QuestionMark) {
                let span = self.take(Token::QuestionMark)?;
                let span = span.merge(self.get_span(&expr));
                expr =
                    self.spans.add(span, Expr::QuestionMark(Box::new(expr)));
            } else if self.peek_is(Token::RoundLeft) {
                let args = self.args()?;
                let span = self.merge_spans(&expr, &args);
                expr = self
                    .spans
                    .add(span, Expr::FunctionCall(Box::new(expr), args));
            } else if self.next_is(Token::Period) {
                // We can have both a tuple field access or a named field.
                // An integer is not a valid identifier so we need to special
                // case this.
                //
                // The token sequence `[Token::Period, Token::Float(_, _)]` will
                // not occur because the lexer will try to peek an integer after
                // a period.
                if let Some(Token::Integer(x, suffix)) = self.peek() {
                    if !suffix.is_empty() {
                        let lbl = format!("invalid suffix `{suffix}`");
                        let new_span = self.next()?.1;
                        return Err(ParseError::custom(
                            "suffixes on tuple indices are not allowed",
                            lbl,
                            new_span,
                        )
                        .into());
                    }
                    let int: usize = x.parse().unwrap();
                    let new_span = self.next()?.1;
                    let int = self.spans.add(new_span, int);
                    let span = self.merge_spans(&expr, &int);
                    expr = self
                        .spans
                        .add(span, Expr::AccessTuple(Box::new(expr), int));
                } else {
                    let ident = self.identifier()?;
                    let span = self.merge_spans(&expr, &ident);
                    expr = self
                        .spans
                        .add(span, Expr::Access(Box::new(expr), ident));
                }
            } else {
                break;
            }
        }

        Ok(expr)
    }

    /// Parse an atom expression
    ///
    /// ```ebnf
    /// Atom ::= '(' Expr? (',' Expr)* ','? ')'
    ///        | ListExpr
    ///        | 'accept' Expr?
    ///        | 'reject' Expr?
    ///        | 'return' Expr?
    ///        | IfExpr
    ///        | MatchExpr
    ///        | Path RecordExpr?
    /// ```
    fn atom(&mut self, r: Restrictions) -> ParseResult<Meta<Expr>> {
        if self.peek_is(Token::RoundLeft) {
            let span_left = self.take(Token::RoundLeft)?;

            // If the next token is `)` then this is a unit expression
            // otherwise it's just parentheses.
            if self.peek_is(Token::RoundRight) {
                let span_right = self.take(Token::RoundRight)?;
                let span = span_left.merge(span_right);
                let literal = self.spans.add(span, Literal::Unit);
                return Ok(Meta {
                    id: literal.id,
                    node: Expr::Literal(literal),
                });
            }

            let expr = self.expr()?;

            if self.peek_is(Token::Comma) {
                // We're doing a tuple now!
                // As soon as we find a comma in a parenthesized expression it
                // becomes a tuple.

                let mut items = Vec::new();
                items.push(expr);

                while self.next_is(Token::Comma) {
                    if self.peek_is(Token::RoundRight) {
                        break;
                    }

                    items.push(self.expr()?);
                }

                let span_right = self.take(Token::RoundRight)?;
                let span = span_left.merge(span_right);

                let expr = Expr::Tuple(items);
                return Ok(self.add_span(span, expr));
            }

            let span_right = self.take(Token::RoundRight)?;

            let paren_expr = Expr::Parentheses(Box::new(expr));
            return Ok(self
                .spans
                .add(span_left.merge(span_right), paren_expr));
        }

        if self.peek_is(Token::SquareLeft) {
            let values = self.separated(
                Token::SquareLeft,
                Token::SquareRight,
                Token::Comma,
                Self::expr,
            )?;
            return Ok(Meta {
                id: values.id,
                node: Expr::List(values.node),
            });
        }

        if self.peek_is(Token::CurlyLeft) {
            let is_anonymous_record = matches!(
                self.peek_many::<2>(),
                Some([Token::CurlyLeft, Token::CurlyRight])
            ) || matches!(
                self.peek_many::<3>(),
                Some([Token::CurlyLeft, Token::Ident(_), Token::Colon])
            );
            if is_anonymous_record {
                let key_values = self.record()?;
                let span = self.spans.get(&key_values);
                return Ok(self.spans.add(span, Expr::Record(key_values)));
            } else {
                let block = self.block()?;
                let span = self.get_span(&block);
                return Ok(self.spans.add(span, Expr::Block(block)));
            }
        }

        if self.peek_is(Token::Keyword(Keyword::Break)) {
            let (_, span) = self.next()?;
            return Ok(self.spans.add(span, Expr::Break));
        }

        if self.peek_is(Token::Keyword(Keyword::Continue)) {
            let (_, span) = self.next()?;
            return Ok(self.spans.add(span, Expr::Continue));
        }

        if let Some(Token::Keyword(
            Keyword::Accept | Keyword::Reject | Keyword::Return,
        )) = self.peek()
        {
            let (t, mut span) = self.next()?;

            let kind = match t {
                Token::Keyword(Keyword::Accept) => ReturnKind::Accept,
                Token::Keyword(Keyword::Reject) => ReturnKind::Reject,
                Token::Keyword(Keyword::Return) => ReturnKind::Return,
                _ => unreachable!(),
            };

            let val = match self.peek() {
                Some(tok) if Self::can_start_expression(tok) => {
                    let expr = self.expr()?;
                    span = span.merge(self.spans.get(expr.id));
                    Some(Box::new(expr))
                }
                _ => None,
            };

            return Ok(self.spans.add(span, Expr::Return(kind, val)));
        }

        if self.peek_is(Token::Keyword(Keyword::If)) {
            return self.if_else();
        }

        if self.peek_is(Token::Keyword(Keyword::Match)) {
            return self.match_expr();
        }

        if self.peek_is(Token::Keyword(Keyword::While)) {
            return self.while_expr();
        }

        if self.peek_is(Token::Keyword(Keyword::For)) {
            return self.for_expr();
        }

        if matches!(
            self.peek(),
            Some(
                Token::Ident(_)
                    | Token::Keyword(
                        Keyword::Super
                            | Keyword::Pkg
                            | Keyword::Dep
                            | Keyword::Std
                    )
            )
        ) {
            let path = self.path()?;
            if !r.forbid_records && self.peek_is(Token::CurlyLeft) {
                let key_values = self.record()?;
                let span = self.merge_spans(&path, &key_values);
                return Ok(self
                    .spans
                    .add(span, Expr::TypedRecord(path, key_values)));
            } else {
                return Ok(Meta {
                    id: path.id,
                    node: Expr::Path(path),
                });
            }
        }

        if self.peek_is(Token::FStringStart) {
            return self.f_string();
        }

        let literal = self.literal()?;

        Ok(Meta {
            id: literal.id,
            node: Expr::Literal(literal),
        })
    }

    fn can_start_expression(tok: &Token) -> bool {
        matches!(
            tok,
            Token::RoundLeft
                | Token::CurlyLeft
                | Token::SquareLeft
                | Token::Ident(..)
                | Token::Bang
                | Token::Bool(_)
                | Token::Integer(_, _)
                | Token::Float(_, _)
                | Token::Hyphen
                | Token::IpV4(_)
                | Token::IpV6(_)
                | Token::Asn(_)
                | Token::String(_)
        )
    }

    /// Parse an if expression
    ///
    /// ```ebnf
    /// IfExpr ::= 'if' Expr Block ('else' (IfExpr | Block))
    /// ```
    fn if_else(&mut self) -> ParseResult<Meta<Expr>> {
        let start = self.take(Token::Keyword(Keyword::If))?;
        let cond = self.expr_no_records()?;
        let then_block = self.block()?;

        if self.next_is(Token::Keyword(Keyword::Else)) {
            let else_block = if self.peek_is(Token::Keyword(Keyword::If)) {
                let expr = self.if_else()?;
                Meta {
                    id: expr.id,
                    node: Block {
                        stmts: Vec::new(),
                        last: Some(Box::new(expr)),
                    },
                }
            } else {
                self.block()?
            };
            let span = start.merge(self.spans.get(&else_block));
            Ok(self.spans.add(
                span,
                Expr::IfElse(Box::new(cond), then_block, Some(else_block)),
            ))
        } else {
            let span = start.merge(self.spans.get(&then_block));
            Ok(self
                .spans
                .add(span, Expr::IfElse(Box::new(cond), then_block, None)))
        }
    }

    /// Parse a while expression
    fn while_expr(&mut self) -> ParseResult<Meta<Expr>> {
        let start = self.take(Token::Keyword(Keyword::While))?;
        let cond = self.expr_no_records()?;
        let block = self.block()?;

        let span = start.merge(self.spans.get(&block));
        Ok(self.spans.add(span, Expr::While(Box::new(cond), block)))
    }

    /// Parse a for expression
    fn for_expr(&mut self) -> ParseResult<Meta<Expr>> {
        let start = self.take(Token::Keyword(Keyword::For))?;
        let ident = self.identifier()?;
        self.take(Token::Keyword(Keyword::In))?;
        let cond = self.expr_no_records()?;
        let block = self.block()?;

        let span = start.merge(self.spans.get(&block));
        Ok(self
            .spans
            .add(span, Expr::For(ident, Box::new(cond), block)))
    }

    /// Parse a match expression
    ///
    /// ```ebnf
    /// MatchExpr    ::= 'match' Expr '{' MatchArm* MatchArmLast? '}'
    /// MatchArm     ::= Pattern ('|' Expr)? '=>' (Block | (Expr ','))
    /// MatchArmLast ::= Pattern ('|' Expr)? '=>' Expr
    /// ```
    fn match_expr(&mut self) -> ParseResult<Meta<Expr>> {
        let start = self.take(Token::Keyword(Keyword::Match))?;
        let expr = self.expr_no_records()?;

        let mut arms = Vec::new();
        let start_arms = self.take(Token::CurlyLeft)?;
        while !self.peek_is(Token::CurlyRight) {
            let variant = self.identifier()?;
            let mut span = self.get_span(&variant);

            let resolved_variant = variant.as_str();

            let pattern = if resolved_variant == "_" {
                Pattern::Underscore
            } else {
                let data_field = if self.peek_is(Token::RoundLeft) {
                    let fields = self.separated(
                        Token::RoundLeft,
                        Token::RoundRight,
                        Token::Comma,
                        Self::identifier,
                    )?;
                    span = self.merge_spans(&variant, &fields);
                    Some(fields)
                } else {
                    None
                };

                Pattern::EnumVariant {
                    variant,
                    fields: data_field,
                }
            };

            let pattern = self.add_span(span, pattern);

            let guard = if self.next_is(Token::Keyword(Keyword::If)) {
                Some(self.expr()?)
            } else {
                None
            };

            self.take(Token::FatArrow)?;

            let body = if self.peek_is(Token::CurlyLeft) {
                let exprs = self.block()?;
                self.next_is(Token::Comma);
                let span = self.spans.get(&exprs);
                self.spans.add(span, Expr::Block(exprs))
            } else {
                let expr = self.expr()?;

                // If this is not the last item, we require a comma, if it is
                // the last one, (i.e. if we get a `}` next), we don't need it.
                if !self.peek_is(Token::CurlyRight) {
                    self.take(Token::Comma)?;
                }

                expr
            };

            let span = self.merge_spans(&pattern, &body);

            arms.push(self.spans.add(
                span,
                MatchArm {
                    pattern,
                    guard,
                    body,
                },
            ))
        }

        let end = self.take(Token::CurlyRight)?;
        let span = start_arms.merge(end);
        let arms = self.spans.add(span, arms);

        let span = start.merge(end);
        let match_expr = self.spans.add(span, Match { expr, arms });
        Ok(self.spans.add(span, Expr::Match(Box::new(match_expr))))
    }

    /// Parse any literal, including prefixes, ip addresses and communities
    fn literal(&mut self) -> ParseResult<Meta<Literal>> {
        // If we see an IpAddress, we need to check whether it is followed by a
        // slash and is therefore a prefix instead.
        if matches!(self.peek(), Some(Token::IpV4(_) | Token::IpV6(_))) {
            let addr = self.ip_address()?;
            return Ok(Meta {
                id: addr.id,
                node: Literal::IpAddress(addr.node),
            });
        }

        self.simple_literal()
    }

    fn ip_address(&mut self) -> ParseResult<Meta<IpAddr>> {
        let (token, span) = self.next()?;
        let addr = match token {
            Token::IpV4(s) => {
                IpAddr::V4(s.parse::<std::net::Ipv4Addr>().map_err(|e| {
                    ParseError::invalid_literal("Ipv4 addresses", s, e, span)
                })?)
            }
            Token::IpV6(s) => {
                IpAddr::V6(s.parse::<std::net::Ipv6Addr>().map_err(|e| {
                    ParseError::invalid_literal("Ipv6 addresses", s, e, span)
                })?)
            }
            _ => {
                return Err(ParseError::expected(
                    "an IP address",
                    token,
                    span,
                )
                .into());
            }
        };
        Ok(self.spans.add(span, addr))
    }

    /// Parse literals that need no complex parsing, just one token
    fn simple_literal(&mut self) -> ParseResult<Meta<Literal>> {
        // TODO: Make proper errors using the spans
        let (token, span) = self.next()?;
        let literal = match token {
            Token::String(s) => {
                // Trim the quotes from the string literal
                let trimmed = &s[1..s.len() - 1];
                // The span starts at the quote so we add one to get to the
                // string content.
                let span = Span {
                    start: span.start + 1,
                    ..span
                };
                let unescaped = unescape_str(trimmed, span)?;
                Literal::String(unescaped)
            }
            Token::Char(s) => {
                // Trim the quotes from the string literal
                let trimmed = &s[1..s.len() - 1];
                // The span starts at the quote so we add one to get to the
                // string content.
                let span = Span {
                    start: span.start + 1,
                    ..span
                };
                let unescaped = unescape_char(trimmed, span)?;
                Literal::Char(unescaped)
            }
            Token::Integer(s, int_ty) => {
                let s = s.replace("_", "");
                match int_ty {
                    "f32" => {
                        let f = s.parse::<f64>().map_err(|e| {
                            ParseError::invalid_literal(
                                "float", token, e, span,
                            )
                        })?;
                        Literal::Float(f, Some(FloatType::F32))
                    }
                    "f64" => {
                        let f = s.parse::<f64>().map_err(|e| {
                            ParseError::invalid_literal(
                                "float", token, e, span,
                            )
                        })?;
                        Literal::Float(f, Some(FloatType::F64))
                    }
                    _ => {
                        let n = s.parse::<i64>().map_err(|e| {
                            ParseError::invalid_literal(
                                "integer", &token, e, span,
                            )
                        })?;
                        let ty = match int_ty {
                            "i8" => Some(IntType::I8),
                            "i16" => Some(IntType::I16),
                            "i32" => Some(IntType::I32),
                            "i64" => Some(IntType::I64),
                            "u8" => Some(IntType::U8),
                            "u16" => Some(IntType::U16),
                            "u32" => Some(IntType::U32),
                            "u64" => Some(IntType::U64),
                            "" => None,
                            _ => {
                                return Err(ParseError::invalid_literal(
                                    "integer",
                                    token,
                                    format!("invalid suffix `{int_ty}`"),
                                    span,
                                )
                                .into());
                            }
                        };
                        Literal::Integer(n, ty)
                    }
                }
            }
            Token::Float(s, float_ty) => {
                let s = s.replace("_", "");
                let f = s.parse::<f64>().map_err(|e| {
                    ParseError::invalid_literal("float", &token, e, span)
                })?;
                let ty = match float_ty {
                    "f32" => Some(FloatType::F32),
                    "f64" => Some(FloatType::F64),
                    "" => None,
                    _ => {
                        return Err(ParseError::invalid_literal(
                            "float",
                            token,
                            format!("invalid suffix `{float_ty}`"),
                            span,
                        )
                        .into());
                    }
                };
                Literal::Float(f, ty)
            }
            Token::Hex(s) => Literal::Integer(
                i64::from_str_radix(&s[2..], 16).map_err(|e| {
                    ParseError::invalid_literal(
                        "hexadecimal integer",
                        token,
                        e,
                        span,
                    )
                })?,
                None,
            ),
            Token::Asn(s) => match s[2..].parse::<u32>() {
                Ok(x) => Literal::Asn(Asn::from_u32(x)),
                Err(e) => {
                    return Err(ParseError::invalid_literal(
                        "AS number",
                        token,
                        e,
                        span,
                    )
                    .into());
                }
            },
            Token::Bool(b) => Literal::Bool(b),
            t => {
                return Err(ParseError::expected("a literal", t, span).into());
            }
        };
        Ok(self.spans.add(span, literal))
    }

    /// Parse an (anonymous) record
    ///
    /// ```ebnf
    /// Record      ::= '{' (RecordField (',' RecordField)* ','? )? '}'
    /// RecordField ::= Identifier ':' ValueExpr
    /// ```
    fn record(&mut self) -> ParseResult<Meta<Record>> {
        let fields = self.separated(
            Token::CurlyLeft,
            Token::CurlyRight,
            Token::Comma,
            |parser| {
                let name = parser.identifier()?;
                parser.take(Token::Colon)?;
                let expr = parser.expr()?;
                let span = parser.merge_spans(&name, &expr);
                Ok(parser.spans.add(span, RecordField { name, expr }))
            },
        )?;

        Ok(Meta {
            id: fields.id,
            node: Record {
                fields: fields.node,
            },
        })
    }

    /// Parse a list of arguments to a method
    ///
    /// ```ebnf
    /// ArgExprList ::= '(' ( ValueExpr (',' ValueExpr)* ','? )? ')'
    /// ```
    pub(super) fn args(&mut self) -> ParseResult<Meta<Vec<Meta<Expr>>>> {
        let args = self.separated(
            Token::RoundLeft,
            Token::RoundRight,
            Token::Comma,
            Self::expr,
        )?;

        Ok(args)
    }

    pub(super) fn type_expr(&mut self) -> ParseResult<Meta<TypeExpr>> {
        let mut type_expr = self.type_expr_atom()?;

        while self.peek_is(Token::QuestionMark) {
            let span = self.spans.get(&type_expr);
            let span2 = self.take(Token::QuestionMark).unwrap();
            let span = span.merge(span2);
            let new_type_expr = TypeExpr::Option(Box::new(type_expr));
            type_expr = self.spans.add(span, new_type_expr);
        }

        Ok(type_expr)
    }

    fn type_expr_atom(&mut self) -> ParseResult<Meta<TypeExpr>> {
        if self.peek_is(Token::Bang) {
            let span = self.take(Token::Bang)?;
            return Ok(self.spans.add(span, TypeExpr::Never));
        }

        if self.peek_is(Token::RoundLeft) {
            let types = self.separated(
                Token::RoundLeft,
                Token::RoundRight,
                Token::Comma,
                Self::type_expr,
            )?;

            if types.is_empty() {
                return Ok(Meta {
                    id: types.id,
                    node: TypeExpr::Unit,
                });
            } else {
                return Ok(Meta {
                    id: types.id,
                    node: TypeExpr::Tuple(types.node),
                });
            }
        }

        if self.peek_is(Token::CurlyLeft) {
            let record_type = self.record_type()?;
            let span = self.get_span(&record_type.fields);
            return Ok(self.spans.add(span, TypeExpr::Record(record_type)));
        }

        let path = self.path()?;
        let path_span = self.get_span(&path);

        Ok(if self.peek_is(Token::SquareLeft) {
            let params = self.separated(
                Token::SquareLeft,
                Token::SquareRight,
                Token::Comma,
                Self::type_expr,
            )?;
            let span = path_span.merge(self.spans.get(&params));
            self.spans.add(span, TypeExpr::Path(path, Some(params)))
        } else {
            self.spans.add(path_span, TypeExpr::Path(path, None))
        })
    }

    pub(super) fn record_type(&mut self) -> ParseResult<RecordType> {
        let fields = self.separated(
            Token::CurlyLeft,
            Token::CurlyRight,
            Token::Comma,
            Self::record_field,
        )?;
        Ok(RecordType { fields })
    }

    fn record_field(&mut self) -> ParseResult<Meta<RecordFieldType>> {
        let name = self.identifier()?;
        self.take(Token::Colon)?;

        let ty = self.type_expr()?;

        let span = self.merge_spans(&name, &ty);
        Ok(self.spans.add(span, RecordFieldType { name, ty }))
    }

    pub(super) fn path(&mut self) -> ParseResult<Meta<Path>> {
        let mut idents = Vec::new();
        idents.push(self.path_item()?);
        loop {
            // We need to be careful to only peek what we need otherwise, it
            // might break f-strings. If the first token is a period then the
            // second can't be an f-string part and we're safe.
            //
            // The token sequence `[Token::Period, Token::Float(_, _)]` will
            // not occur because the lexer will try to peek an integer after
            // a period.
            if self.peek_is(Token::Period)
                && let Some([Token::Period, Token::Integer(_, _)]) =
                    self.peek_many()
            {
                break;
            }

            if !self.next_is(Token::Period) {
                break;
            }
            idents.push(self.path_item()?);
        }
        let span =
            self.merge_spans(idents.first().unwrap(), idents.last().unwrap());
        Ok(self.add_span(span, Path { idents }))
    }

    pub(super) fn path_expr(&mut self) -> ParseResult<Meta<ImportPath>> {
        let mut path = Path { idents: Vec::new() };
        loop {
            if self.peek_is(Token::CurlyLeft) {
                let group = self.path_list()?;
                let mut span = self.get_span(&group);
                let path = if let Some(ident) = path.idents.first() {
                    let path_span =
                        self.merge_spans(ident, path.idents.last().unwrap());
                    span = span.merge(path_span);
                    Some(self.add_span(path_span, path))
                } else {
                    None
                };
                return Ok(self.add_span(
                    span,
                    ImportPath {
                        path,
                        group: Some(group),
                    },
                ));
            }

            let ident: Meta<Identifier> = self.path_item()?;
            path.idents.push(ident);

            if !self.next_is(Token::Period) {
                let span = self.merge_spans(
                    path.idents.first().unwrap(),
                    path.idents.last().unwrap(),
                );
                let path = self.add_span(span, path);
                return Ok(self.add_span(
                    span,
                    ImportPath {
                        path: Some(path),
                        group: None,
                    },
                ));
            }
        }
    }

    fn path_list(&mut self) -> ParseResult<Meta<Vec<Meta<ImportPath>>>> {
        let mut paths: Vec<Meta<ImportPath>> = Vec::new();
        let start = self.take(Token::CurlyLeft)?;
        loop {
            let path = self.path_expr()?;
            paths.push(path);
            if !self.next_is(Token::Comma) {
                break;
            }
        }
        let end = self.take(Token::CurlyRight)?;
        let span = start.merge(end);
        Ok(self.add_span(span, paths))
    }

    fn path_item(&mut self) -> ParseResult<Meta<Identifier>> {
        let (tok, span) = self.next()?;
        let ident: Identifier = match tok {
            Token::Keyword(Keyword::Pkg) => "pkg".into(),
            Token::Keyword(Keyword::Dep) => "dep".into(),
            Token::Keyword(Keyword::Super) => "super".into(),
            Token::Keyword(Keyword::Std) => "std".into(),
            Token::Ident(s) => s.into(),
            _ => {
                let mut err = ParseError::expected(
                    "an identifier, `super`, `pkg`, `std` or `dep`",
                    tok.clone(),
                    span,
                );
                if matches!(tok, Token::Keyword(_)) {
                    err = err.with_note(format!(
                        "`{tok}` is a keyword and cannot be used as an identifier."
                    ));
                }
                return Err(err.into());
            }
        };
        Ok(self.spans.add(span, ident))
    }

    /// Whether the next token can start a path
    ///
    /// This must accept the same tokens as [`Self::path_item`].
    fn peek_is_path_start(&mut self) -> bool {
        matches!(
            self.peek(),
            Some(
                Token::Ident(_)
                    | Token::Keyword(
                        Keyword::Super
                            | Keyword::Pkg
                            | Keyword::Dep
                            | Keyword::Std
                    )
            )
        )
    }

    fn f_string(&mut self) -> ParseResult<Meta<Expr>> {
        let mut parts = Vec::new();

        let start_span = self.take(Token::FStringStart)?;

        // TODO: we need to properly unescape the `{{` and `}}`
        while let Some((part, span)) = self.lexer.f_string_part() {
            let (FStringToken::StringEnd(s)
            | FStringToken::StringIntermediate(s)) = &part;

            if !s.is_empty() {
                let span = Span {
                    file: self.file,
                    start: span.start,
                    end: span.end,
                };
                let s = unescape_str(s, span)?;
                let s = s.replace("{{", "{").replace("}}", "}");
                parts.push(self.spans.add(span, FStringPart::String(s)));
            }

            if matches!(part, FStringToken::StringEnd(_)) {
                // span stops before the closing quote; include it
                let end = span.end + 1;
                self.prev_end = end;
                let span =
                    start_span.merge(Span::new(self.file, span.start..end));
                return Ok(self.spans.add(span, Expr::FString(parts)));
            }

            self.take(Token::CurlyLeft)?;
            let expr = self.expr()?;

            // Do not use the same id as expr here. We need separate ids
            // to associate the proper function data to it.
            let span = self.spans.get(&expr);

            parts.push(self.spans.add(span, FStringPart::Expr(expr)));
            self.take(Token::CurlyRight)?;
        }

        Err(ParseError {
            kind: ParseErrorKind::EndOfInput,
            location: Span::new(
                self.file,
                self.file_length..self.file_length,
            ),
            note: None,
            hints: Vec::new(),
        }
        .into())
    }
}

fn unescape_char(s: &str, span: Span) -> ParseResult<char> {
    rustc_literal_escaper::unescape_char(s)
        .map_err(|e| ParseError::escape(&e, span).into())
}

fn unescape_str(s: &str, span: Span) -> ParseResult<String> {
    let mut unescaped = String::new();
    let mut errors = Vec::new();
    rustc_literal_escaper::unescape_str(s, |range: Range<usize>, res| {
        match res {
            Ok(ch) => unescaped.push(ch),
            Err(e) => errors.push((range, e)),
        }
    });

    // We don't care about these because they are not errors but
    // warnings.
    // TODO: Print these warnings
    errors.retain(|(_, e)| e.is_fatal());

    if let Some((range, e)) = errors.first() {
        let start = span.start + range.start;
        let end = span.start + range.end;
        let span = Span::new(span.file, start..end);
        Err(ParseError::escape(e, span).into())
    } else {
        Ok(unescaped)
    }
}
