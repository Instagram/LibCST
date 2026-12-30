// Copyright (c) Meta Platforms, Inc. and affiliates.
//
// This source code is licensed under the MIT license found in the
// LICENSE file in the root directory of this source tree.

//! Builds the deflated CST from Ruff's AST instead of the PEG grammar.
//!
//! Ruff's parser decides the structure. The token stream, walked once in source order, supplies
//! every keyword, operator, bracket and redundant parenthesis that the CST refers to, and the
//! nodes are assembled with the same `make_*` helpers the grammar uses, so the result matches
//! what the grammar would have produced.
//!
//! Parentheses that Ruff's AST drops are recovered from token positions: the tokens between the
//! current position and the start of an expression's range are its opening parentheses, and the
//! same number of closing parentheses follow its end.

use ruff_python_ast as ast;
use ruff_python_ast::ArgOrKeyword;
use ruff_python_ast::FStringPartRef;
use ruff_python_ast::InterpolatedStringElement;
use ruff_text_size::Ranged;

use super::*;
use crate::parser::UnsupportedSyntax;

/// Why the builder stopped, and where the token it stopped at starts.
#[derive(Debug)]
pub(crate) struct BuildError {
    pub(crate) kind: UnsupportedSyntax,
    pub(crate) offset: ruff_text_size::TextSize,
}

type BuildResult<T> = std::result::Result<T, UnsupportedSyntax>;

/// Like Ruff's parser, recurse on the current stack while nesting is shallow, and past that depth
/// grow the stack by `STACK_SIZE` whenever less than `STACK_RED_ZONE` is left. This only protects
/// building the CST: inflating, codegen and dropping it, and dropping Ruff's AST, still recurse
/// on the current stack, as in upstream.
const MAX_UNCHECKED_DEPTH: usize = 20;
const STACK_RED_ZONE: usize = 100 * 1024;
const STACK_SIZE: usize = 1024 * 1024;

/// Builds the deflated module for `module`, whose tokens are `tokens`.
pub(crate) fn build_module<'r, 'a>(
    tokens: &'r TokVec<'a>,
    module: &ast::ModModule,
    encoding: Option<&str>,
) -> std::result::Result<Module<'r, 'a>, BuildError> {
    Builder::new(tokens).finish(|b| {
        let body = b.statements(&module.body)?;
        let eof = b.expect_type(EndMarker)?;
        Ok(make_module(body, eof, encoding.unwrap_or("utf-8")))
    })
}

/// Builds the one statement `module` holds.
pub(crate) fn build_statement<'r, 'a>(
    tokens: &'r TokVec<'a>,
    module: &ast::ModModule,
) -> std::result::Result<Statement<'r, 'a>, BuildError> {
    Builder::new(tokens).finish(|b| {
        let mut statements = b.statements(&module.body)?;
        b.expect_type(EndMarker)?;
        match (statements.pop(), statements.is_empty()) {
            (Some(statement), true) => Ok(statement),
            _ => Err(UnsupportedSyntax::Unexpected("number of statements")),
        }
    })
}

/// Builds the expression `module` holds as its only statement.
pub(crate) fn build_expression<'r, 'a>(
    tokens: &'r TokVec<'a>,
    module: &ast::ModModule,
) -> std::result::Result<Expression<'r, 'a>, BuildError> {
    Builder::new(tokens).finish(|b| {
        let [ast::Stmt::Expr(stmt)] = &module.body[..] else {
            return Err(UnsupportedSyntax::Unexpected("statement in an expression"));
        };
        // Like the grammar's `star_expressions`, accept `yield` only in parentheses.
        if matches!(*stmt.value, ast::Expr::Yield(_) | ast::Expr::YieldFrom(_))
            && b.parens_before(stmt.value.start().to_usize()) == 0
        {
            return Err(UnsupportedSyntax::Unexpected("unparenthesized yield"));
        }
        let expr = b.expr(&stmt.value)?;
        b.expect_type(NL)?;
        b.expect_type(EndMarker)?;
        Ok(expr)
    })
}

struct Builder<'r, 'a> {
    toks: &'r [Token<'a>],
    pos: usize,
    /// How many recursive builder calls enclose the current one.
    depth: usize,
}

type Separated<'r, 'a, T> = (T, Vec<(Comma<'r, 'a>, T)>, Option<Comma<'r, 'a>>);

impl<'r, 'a> Builder<'r, 'a> {
    fn new(tokens: &'r TokVec<'a>) -> Self {
        Self {
            toks: &tokens.0,
            pos: 0,
            depth: 0,
        }
    }

    /// Runs `f` one nesting level deeper.
    #[inline]
    fn nested<T>(&mut self, f: impl FnOnce(&mut Self) -> T) -> T {
        self.depth += 1;
        let result = if self.depth > MAX_UNCHECKED_DEPTH {
            self.grow_stack(f)
        } else {
            f(self)
        };
        self.depth -= 1;
        result
    }

    /// Probing the stack accesses thread-local state, so keep it out of the shallow path, as
    /// Ruff's parser does.
    #[cold]
    fn grow_stack<T>(&mut self, f: impl FnOnce(&mut Self) -> T) -> T {
        stacker::maybe_grow(STACK_RED_ZONE, STACK_SIZE, || f(self))
    }

    /// Runs `build`, recording where it stopped if it fails.
    fn finish<T>(
        mut self,
        build: impl FnOnce(&mut Self) -> BuildResult<T>,
    ) -> std::result::Result<T, BuildError> {
        build(&mut self).map_err(|kind| BuildError {
            kind,
            offset: self.peek().range.start(),
        })
    }

    // Tokens

    fn peek(&self) -> TokenRef<'r, 'a> {
        let toks = self.toks;
        &toks[self.pos.min(toks.len() - 1)]
    }

    fn bump(&mut self) -> TokenRef<'r, 'a> {
        let tok = self.peek();
        self.pos += 1;
        tok
    }

    fn offset(&self) -> usize {
        self.peek().range.start().to_usize()
    }

    fn at(&self, s: &str) -> bool {
        self.peek().string == s
    }

    fn eat(&mut self, s: &str) -> Option<TokenRef<'r, 'a>> {
        self.at(s).then(|| self.bump())
    }

    fn expect_tok(&mut self, s: &'static str) -> BuildResult<TokenRef<'r, 'a>> {
        self.eat(s).ok_or(UnsupportedSyntax::Token(s))
    }

    fn expect_type(&mut self, tok_type: TokType) -> BuildResult<TokenRef<'r, 'a>> {
        if self.peek().r#type == tok_type {
            Ok(self.bump())
        } else {
            Err(UnsupportedSyntax::TokenType(tok_type))
        }
    }

    fn name(&mut self) -> BuildResult<Name<'r, 'a>> {
        Ok(make_name(self.expect_type(NameTok)?))
    }

    /// Builds `items` separated by commas, plus a trailing comma if one follows.
    fn separated<I: Copy, T>(
        &mut self,
        items: impl IntoIterator<Item = I>,
        mut build: impl FnMut(&mut Self, I) -> BuildResult<T>,
    ) -> BuildResult<Separated<'r, 'a, T>> {
        let mut items = items.into_iter();
        let first = items
            .next()
            .ok_or(UnsupportedSyntax::Unexpected("empty list"))?;
        let first = build(self, first)?;
        let mut rest = Vec::with_capacity(items.size_hint().0);
        for item in items {
            let comma = make_comma(self.expect_tok(",")?);
            rest.push((comma, build(self, item)?));
        }
        let trailing = self.eat(",").map(make_comma);
        Ok((first, rest, trailing))
    }

    fn comma_separated<I: Copy, T: WithComma<'r, 'a>>(
        &mut self,
        items: impl IntoIterator<Item = I>,
        build: impl FnMut(&mut Self, I) -> BuildResult<T>,
    ) -> BuildResult<Vec<T>> {
        let items = items.into_iter();
        let count = items.size_hint().0;
        self.comma_separated_with_capacity(items, count, build)
    }

    /// Builds `items` separated by commas, attaching each comma to the item before it.
    fn comma_separated_with_capacity<I: Copy, T: WithComma<'r, 'a>>(
        &mut self,
        items: impl IntoIterator<Item = I>,
        capacity: usize,
        mut build: impl FnMut(&mut Self, I) -> BuildResult<T>,
    ) -> BuildResult<Vec<T>> {
        let mut items = items.into_iter();
        let first = items
            .next()
            .ok_or(UnsupportedSyntax::Unexpected("empty list"))?;
        let mut current = build(self, first)?;
        let mut out = Vec::with_capacity(capacity);
        for item in items {
            let comma = make_comma(self.expect_tok(",")?);
            out.push(current.with_comma(comma));
            current = build(self, item)?;
        }
        if let Some(comma) = self.eat(",") {
            current = current.with_comma(make_comma(comma));
        }
        out.push(current);
        Ok(out)
    }

    // Statements

    fn statements(&mut self, stmts: &[ast::Stmt]) -> BuildResult<Vec<Statement<'r, 'a>>> {
        let mut out = Vec::with_capacity(stmts.len());
        let mut rest = stmts;
        while let Some(stmt) = rest.first() {
            if let Some(compound) = self.compound_stmt(stmt)? {
                out.push(Statement::Compound(compound));
                rest = &rest[1..];
            } else {
                let (parts, consumed) = self.simple_stmts(rest)?;
                out.push(Statement::Simple(make_simple_statement_line(parts)));
                rest = &rest[consumed..];
            }
        }
        Ok(out)
    }

    /// Builds the small statements on one logical line, starting with `stmts[0]`. Returns how many
    /// statements the line holds.
    fn simple_stmts(
        &mut self,
        stmts: &[ast::Stmt],
    ) -> BuildResult<(SimpleStatementParts<'r, 'a>, usize)> {
        let first_tok = self.peek();
        let first = stmts
            .first()
            .ok_or(UnsupportedSyntax::Unexpected("empty statement suite"))?;
        let first_statement = self.small_stmt(first)?;
        let mut rest = Vec::new();
        let mut last_semi = None;
        while let Some(semi) = self.eat(";") {
            if self.peek().r#type == NL {
                last_semi = Some(semi);
                break;
            }
            let stmt = stmts
                .get(rest.len() + 1)
                .ok_or(UnsupportedSyntax::Unexpected("statement after ';'"))?;
            rest.push((semi, self.small_stmt(stmt)?));
        }
        let nl = self.expect_type(NL)?;
        let consumed = rest.len() + 1;
        let parts = SimpleStatementParts {
            first_tok,
            first_statement,
            rest,
            last_semi,
            nl,
        };
        Ok((parts, consumed))
    }

    fn block(&mut self, body: &[ast::Stmt]) -> BuildResult<Suite<'r, 'a>> {
        if self.peek().r#type != NL {
            let (parts, consumed) = self.simple_stmts(body)?;
            if consumed != body.len() {
                return Err(UnsupportedSyntax::Unexpected("statement suite"));
            }
            return Ok(make_simple_statement_suite(parts));
        }
        let nl = self.bump();
        let indent = self.expect_type(Indent)?;
        let statements = self.nested(|b| b.statements(body))?;
        let dedent = self.expect_type(Dedent)?;
        Ok(make_indented_block(nl, indent, statements, dedent))
    }

    fn else_block(&mut self, body: &[ast::Stmt]) -> BuildResult<Option<Else<'r, 'a>>> {
        if body.is_empty() {
            return Ok(None);
        }
        let else_tok = self.expect_tok("else")?;
        let colon = self.expect_tok(":")?;
        Ok(Some(make_else(else_tok, colon, self.block(body)?)))
    }

    fn small_stmt(&mut self, stmt: &ast::Stmt) -> BuildResult<SmallStatement<'r, 'a>> {
        Ok(match stmt {
            ast::Stmt::Expr(s) => SmallStatement::Expr(Expr {
                value: self.expr(&s.value)?,
                semicolon: None,
            }),
            ast::Stmt::Assign(s) => {
                let mut lhs = Vec::with_capacity(s.targets.len());
                for target in &s.targets {
                    let target = self.assign_target(target)?;
                    lhs.push((target, self.expect_tok("=")?));
                }
                SmallStatement::Assign(make_assignment(lhs, self.expr(&s.value)?))
            }
            ast::Stmt::AugAssign(s) => {
                let target = self.assign_target(&s.target)?;
                let op = make_aug_op(self.bump())
                    .map_err(|_| UnsupportedSyntax::Unexpected("augmented assignment"))?;
                SmallStatement::AugAssign(make_aug_assign(target, op, self.expr(&s.value)?))
            }
            ast::Stmt::AnnAssign(s) => {
                if self.offset() < s.target.start().to_usize() {
                    // The grammar has no rule for an annotated target in redundant parentheses,
                    // such as `(a): int` or `(a.b): int`. In `(a).b: int` the target starts at `(`.
                    return Err(UnsupportedSyntax::Unexpected(
                        "parenthesized annotated target",
                    ));
                }
                let target = self.assign_target(&s.target)?;
                let colon = self.expect_tok(":")?;
                let annotation = self.expr(&s.annotation)?;
                let rhs = match &s.value {
                    Some(value) => {
                        let eq = self.expect_tok("=")?;
                        Some((eq, self.expr(value)?))
                    }
                    None => None,
                };
                SmallStatement::AnnAssign(make_ann_assignment(target, colon, annotation, rhs))
            }
            ast::Stmt::Return(s) => {
                let kw = self.expect_tok("return")?;
                let value = self.opt_expr(s.value.as_deref())?;
                SmallStatement::Return(make_return(kw, value))
            }
            ast::Stmt::Raise(s) => {
                let kw = self.expect_tok("raise")?;
                let exc = self.opt_expr(s.exc.as_deref())?;
                let cause = match &s.cause {
                    Some(cause) => {
                        let from = self.expect_tok("from")?;
                        Some((from, self.expr(cause)?))
                    }
                    None => None,
                };
                SmallStatement::Raise(make_raise(kw, exc, cause))
            }
            ast::Stmt::Pass(_) => {
                self.expect_tok("pass")?;
                SmallStatement::Pass(Pass { semicolon: None })
            }
            ast::Stmt::Break(_) => {
                self.expect_tok("break")?;
                SmallStatement::Break(Break { semicolon: None })
            }
            ast::Stmt::Continue(_) => {
                self.expect_tok("continue")?;
                SmallStatement::Continue(Continue { semicolon: None })
            }
            ast::Stmt::Global(s) => {
                let kw = self.expect_tok("global")?;
                let (init, last) = self.name_list(&s.names)?;
                SmallStatement::Global(make_global(kw, init, last))
            }
            ast::Stmt::Nonlocal(s) => {
                let kw = self.expect_tok("nonlocal")?;
                let (init, last) = self.name_list(&s.names)?;
                SmallStatement::Nonlocal(make_nonlocal(kw, init, last))
            }
            ast::Stmt::Delete(s) => {
                let kw = self.expect_tok("del")?;
                SmallStatement::Del(make_del(kw, self.del_targets(&s.targets)?))
            }
            ast::Stmt::Assert(s) => {
                let kw = self.expect_tok("assert")?;
                let test = self.expr(&s.test)?;
                let msg = match &s.msg {
                    Some(msg) => {
                        let comma = make_comma(self.expect_tok(",")?);
                        Some((comma, self.expr(msg)?))
                    }
                    None => None,
                };
                SmallStatement::Assert(make_assert(kw, test, msg))
            }
            ast::Stmt::Import(s) => self.import(s)?,
            ast::Stmt::ImportFrom(s) => self.import_from(s)?,
            ast::Stmt::TypeAlias(s) => {
                let kw = self.expect_tok("type")?;
                let name = self.name()?;
                let type_params = self.opt_type_params(s.type_params.as_deref())?;
                let eq = self.expect_tok("=")?;
                let value = self.expr(&s.value)?;
                SmallStatement::TypeAlias(make_type_alias(kw, name, type_params, eq, value))
            }
            _ => return Err(UnsupportedSyntax::Unexpected("statement")),
        })
    }

    fn name_list(
        &mut self,
        names: &[ast::Identifier],
    ) -> BuildResult<(Vec<(Name<'r, 'a>, Comma<'r, 'a>)>, Name<'r, 'a>)> {
        let mut init = Vec::with_capacity(names.len());
        for _ in 1..names.len() {
            let name = self.name()?;
            init.push((name, make_comma(self.expect_tok(",")?)));
        }
        Ok((init, self.name()?))
    }

    fn del_targets(&mut self, targets: &[ast::Expr]) -> BuildResult<DelTargetExpression<'r, 'a>> {
        let (first, rest, trailing) = self.separated(targets, |b, t| b.del_target(t))?;
        if rest.is_empty() && trailing.is_none() {
            return Ok(first);
        }
        let first = first.into();
        let rest = rest.into_iter().map(|(c, t)| (c, t.into())).collect();
        Ok(make_del_tuple(
            None,
            comma_separate(first, rest, trailing),
            None,
        ))
    }

    fn del_target(&mut self, target: &ast::Expr) -> BuildResult<DelTargetExpression<'r, 'a>> {
        Ok(match self.expr(target)? {
            Expression::Name(n) => DelTargetExpression::Name(n),
            Expression::Attribute(a) => DelTargetExpression::Attribute(a),
            Expression::Tuple(t) => DelTargetExpression::Tuple(t),
            Expression::List(l) => DelTargetExpression::List(l),
            Expression::Subscript(s) => DelTargetExpression::Subscript(s),
            _ => return Err(UnsupportedSyntax::Unexpected("del target")),
        })
    }

    fn import(&mut self, s: &ast::StmtImport) -> BuildResult<SmallStatement<'r, 'a>> {
        let lazy = if s.is_lazy {
            Some(self.expect_tok("lazy")?)
        } else {
            None
        };
        let import = self.expect_tok("import")?;
        let names = self.dotted_as_names(&s.names)?;
        Ok(match lazy {
            Some(lazy) => SmallStatement::LazyImport(make_lazy_import(lazy, import, names)),
            None => SmallStatement::Import(make_import(import, names)),
        })
    }

    fn dotted_as_names(&mut self, aliases: &[ast::Alias]) -> BuildResult<Vec<ImportAlias<'r, 'a>>> {
        let mut out = Vec::with_capacity(aliases.len());
        for (i, alias) in aliases.iter().enumerate() {
            let name = self.dotted_name(alias.name.end().to_usize())?;
            let mut alias = make_import_alias(name, self.as_name(alias.asname.as_ref())?);
            if i + 1 < aliases.len() {
                alias = alias.with_comma(make_comma(self.expect_tok(",")?));
            }
            out.push(alias);
        }
        Ok(out)
    }

    /// A dotted name that ends at `end`.
    fn dotted_name(&mut self, end: usize) -> BuildResult<NameOrAttribute<'r, 'a>> {
        let first = self.name()?;
        let mut tail = Vec::new();
        while self.offset() < end {
            let dot = self.expect_tok(".")?;
            tail.push((dot, self.name()?));
        }
        Ok(make_name_or_attr(first, tail))
    }

    fn as_name(
        &mut self,
        asname: Option<&ast::Identifier>,
    ) -> BuildResult<Option<(TokenRef<'r, 'a>, Name<'r, 'a>)>> {
        if asname.is_none() {
            return Ok(None);
        }
        let as_tok = self.expect_tok("as")?;
        Ok(Some((as_tok, self.name()?)))
    }

    fn import_from(&mut self, s: &ast::StmtImportFrom) -> BuildResult<SmallStatement<'r, 'a>> {
        let lazy = if s.is_lazy {
            Some(self.expect_tok("lazy")?)
        } else {
            None
        };
        let from = self.expect_tok("from")?;
        let mut dots = Vec::new();
        loop {
            match self.peek().string {
                "." => dots.push(make_dot(self.bump())),
                "..." => {
                    let tok = self.bump();
                    dots.extend([make_dot(tok), make_dot(tok), make_dot(tok)]);
                }
                _ => break,
            }
        }
        let module = match &s.module {
            Some(module) => Some(self.dotted_name(module.end().to_usize())?),
            None => None,
        };
        let import = self.expect_tok("import")?;
        let names = if self.at("*") {
            self.bump();
            (None, ImportNames::Star(make_importstar()), None)
        } else if let Some(lpar) = self.eat("(") {
            let mut aliases = self.import_from_as_names(&s.names)?;
            if let Some(comma) = self.eat(",") {
                if let Some(last) = aliases.last_mut() {
                    last.comma = Some(make_comma(comma));
                }
            }
            let rpar = self.expect_tok(")")?;
            (
                Some(make_lpar(lpar)),
                ImportNames::Aliases(aliases),
                Some(make_rpar(rpar)),
            )
        } else {
            let aliases = self.import_from_as_names(&s.names)?;
            (None, ImportNames::Aliases(aliases), None)
        };
        Ok(match lazy {
            Some(lazy) => SmallStatement::LazyImportFrom(make_lazy_import_from(
                lazy, from, dots, module, import, names,
            )),
            None => SmallStatement::ImportFrom(make_import_from(from, dots, module, import, names)),
        })
    }

    fn import_from_as_names(
        &mut self,
        aliases: &[ast::Alias],
    ) -> BuildResult<Vec<ImportAlias<'r, 'a>>> {
        if aliases.is_empty() {
            return Err(UnsupportedSyntax::Unexpected("empty import"));
        }
        // A trailing comma is only allowed in parentheses, where the caller attaches it.
        self.comma_list_without_last_comma(aliases, |b, alias| {
            let name = NameOrAttribute::N(Box::new(b.name()?));
            Ok(make_import_alias(name, b.as_name(alias.asname.as_ref())?))
        })
    }

    fn compound_stmt(
        &mut self,
        stmt: &ast::Stmt,
    ) -> BuildResult<Option<CompoundStatement<'r, 'a>>> {
        Ok(Some(match stmt {
            ast::Stmt::If(s) => CompoundStatement::If(self.if_stmt(
                "if",
                &s.test,
                &s.body,
                &s.elif_else_clauses,
                false,
            )?),
            ast::Stmt::While(s) => {
                let kw = self.expect_tok("while")?;
                let test = self.expr(&s.test)?;
                let colon = self.expect_tok(":")?;
                let body = self.block(&s.body)?;
                let orelse = self.else_block(&s.orelse)?;
                CompoundStatement::While(make_while(kw, test, colon, body, orelse))
            }
            ast::Stmt::For(s) => {
                let async_tok = self.opt_async(s.is_async)?;
                let for_tok = self.expect_tok("for")?;
                let target = self.assign_target(&s.target)?;
                let in_tok = self.expect_tok("in")?;
                let iter = self.expr(&s.iter)?;
                let colon = self.expect_tok(":")?;
                let body = self.block(&s.body)?;
                let orelse = self.else_block(&s.orelse)?;
                CompoundStatement::For(make_for(
                    async_tok, for_tok, target, in_tok, iter, colon, body, orelse,
                ))
            }
            ast::Stmt::Try(s) => self.try_stmt(s)?,
            ast::Stmt::With(s) => CompoundStatement::With(self.with_stmt(s)?),
            ast::Stmt::FunctionDef(s) => CompoundStatement::FunctionDef(self.function_def(s)?),
            ast::Stmt::ClassDef(s) => CompoundStatement::ClassDef(self.class_def(s)?),
            ast::Stmt::Match(s) => CompoundStatement::Match(self.match_stmt(s)?),
            _ => return Ok(None),
        }))
    }

    fn opt_async(&mut self, is_async: bool) -> BuildResult<Option<TokenRef<'r, 'a>>> {
        if is_async {
            Ok(Some(self.expect_type(Async)?))
        } else {
            Ok(None)
        }
    }

    fn if_stmt(
        &mut self,
        keyword: &'static str,
        test: &ast::Expr,
        body: &[ast::Stmt],
        clauses: &[ast::ElifElseClause],
        is_elif: bool,
    ) -> BuildResult<If<'r, 'a>> {
        let if_tok = self.expect_tok(keyword)?;
        let test = self.expr(test)?;
        let colon = self.expect_tok(":")?;
        let block = self.block(body)?;
        let orelse = match clauses.split_first() {
            None => None,
            Some((clause, rest)) => match &clause.test {
                // An `elif` chain recurses at one indentation level.
                Some(test) => {
                    Some(OrElse::Elif(self.nested(|b| {
                        b.if_stmt("elif", test, &clause.body, rest, true)
                    })?))
                }
                None => self.else_block(&clause.body)?.map(OrElse::Else),
            },
        };
        Ok(make_if(if_tok, test, colon, block, orelse, is_elif))
    }

    fn try_stmt(&mut self, s: &ast::StmtTry) -> BuildResult<CompoundStatement<'r, 'a>> {
        let kw = self.expect_tok("try")?;
        self.expect_tok(":")?;
        let body = self.block(&s.body)?;
        let mut handlers = Vec::with_capacity(s.handlers.len());
        let mut star_handlers = Vec::new();
        for ast::ExceptHandler::ExceptHandler(h) in &s.handlers {
            let except_tok = self.expect_tok("except")?;
            let star_tok = if s.is_star {
                Some(self.expect_tok("*")?)
            } else {
                None
            };
            let r#type = self.opt_expr(h.type_.as_deref())?;
            let name = self.as_name(h.name.as_ref())?;
            let colon = self.expect_tok(":")?;
            let block = self.block(&h.body)?;
            match (star_tok, r#type) {
                (Some(star), Some(r#type)) => star_handlers.push(make_except_star(
                    except_tok, star, r#type, name, colon, block,
                )),
                (None, r#type) => {
                    handlers.push(make_except(except_tok, r#type, name, colon, block))
                }
                (Some(_), None) => {
                    return Err(UnsupportedSyntax::Unexpected("except* without a type"));
                }
            }
        }
        // Ruff only rejects a try with neither except nor finally, so an else before a
        // finally reaches here without a handler, which no Try can hold.
        if s.handlers.is_empty() && !s.orelse.is_empty() {
            return Err(UnsupportedSyntax::Unexpected("try else without an except"));
        }
        let orelse = self.else_block(&s.orelse)?;
        let finalbody = if s.finalbody.is_empty() {
            None
        } else {
            let finally_tok = self.expect_tok("finally")?;
            let colon = self.expect_tok(":")?;
            Some(make_finally(finally_tok, colon, self.block(&s.finalbody)?))
        };
        Ok(if s.is_star {
            CompoundStatement::TryStar(make_try_star(kw, body, star_handlers, orelse, finalbody))
        } else {
            CompoundStatement::Try(make_try(kw, body, handlers, orelse, finalbody))
        })
    }

    fn with_stmt(&mut self, s: &ast::StmtWith) -> BuildResult<With<'r, 'a>> {
        let async_tok = self.opt_async(s.is_async)?;
        let with_tok = self.expect_tok("with")?;
        let (lpar, items, rpar) = if self.parenthesized_with_items(s) {
            let lpar = make_lpar(self.bump());
            let items = self.comma_separated(&s.items, |b, item| b.with_item(item))?;
            let rpar = make_rpar(self.expect_tok(")")?);
            (Some(lpar), items, Some(rpar))
        } else {
            let items = self.comma_separated(&s.items, |b, item| b.with_item(item))?;
            (None, items, None)
        };
        let colon = self.expect_tok(":")?;
        let body = self.block(&s.body)?;
        Ok(make_with(
            async_tok, with_tok, lpar, items, rpar, colon, body,
        ))
    }

    /// Whether the grammar reads `with (...):` as parenthesized items: the parenthesis closes right
    /// before the colon, it is not part of the first item (`with (a, *b):` is one tuple), and no
    /// item is a bare walrus, starred or yield expression, which the grammar's `with_item` rejects.
    fn parenthesized_with_items(&self, s: &ast::StmtWith) -> bool {
        let closes_before_colon = self.at("(")
            && self
                .matching_close(self.pos)
                .is_some_and(|close| self.toks.get(close + 1).is_some_and(|t| t.string == ":"));
        closes_before_colon
            && s.items.iter().enumerate().all(|(i, item)| {
                // The first item's parentheses include the statement's.
                let parens = self.parens_before(item.context_expr.start().to_usize());
                let Some(own_parens) = parens.checked_sub(usize::from(i == 0)) else {
                    return false;
                };
                own_parens > 0
                    || !matches!(
                        item.context_expr,
                        ast::Expr::Yield(_)
                            | ast::Expr::YieldFrom(_)
                            | ast::Expr::Starred(_)
                            | ast::Expr::Named(_)
                    )
            })
    }

    /// How many `(` tokens directly precede the token at byte `offset`.
    fn parens_before(&self, offset: usize) -> usize {
        let rest = self.toks.get(self.pos..).unwrap_or_default();
        let end = rest.partition_point(|t| t.range.start().to_usize() < offset);
        rest[..end]
            .iter()
            .rev()
            .take_while(|t| t.string == "(")
            .count()
    }

    /// The index of the bracket that closes the one at token `open`.
    fn matching_close(&self, open: usize) -> Option<usize> {
        let mut depth = 0usize;
        for (i, tok) in self.toks.iter().enumerate().skip(open) {
            // Only operator tokens: an f-string's text can be a lone bracket.
            if tok.r#type != TokType::Op {
                continue;
            }
            match tok.string {
                "(" | "[" | "{" => depth += 1,
                ")" | "]" | "}" => {
                    depth = depth.checked_sub(1)?;
                    if depth == 0 {
                        return Some(i);
                    }
                }
                _ => {}
            }
        }
        None
    }

    /// Whether the token at byte `start` opens brackets that close at byte `end`.
    fn bracketed(&self, start: usize, end: usize) -> bool {
        let rest = self.toks.get(self.pos..).unwrap_or_default();
        let open = self.pos + rest.partition_point(|t| t.range.start().to_usize() < start);
        self.toks
            .get(open)
            .is_some_and(|t| t.string == "(" || t.string == "[")
            && self
                .matching_close(open)
                .is_some_and(|close| self.toks[close].range.end().to_usize() == end)
    }

    fn with_item(&mut self, item: &ast::WithItem) -> BuildResult<WithItem<'r, 'a>> {
        let e = self.expr(&item.context_expr)?;
        Ok(match &item.optional_vars {
            Some(vars) => {
                let as_tok = self.expect_tok("as")?;
                make_with_item(e, Some(as_tok), Some(self.assign_target(vars)?))
            }
            None => make_with_item(e, None, None),
        })
    }

    fn decorators(&mut self, decorators: &[ast::Decorator]) -> BuildResult<Vec<Decorator<'r, 'a>>> {
        decorators
            .iter()
            .map(|d| {
                let at = self.expect_tok("@")?;
                let e = self.expr(&d.expression)?;
                Ok(make_decorator(at, e, self.expect_type(NL)?))
            })
            .collect()
    }

    fn function_def(&mut self, s: &ast::StmtFunctionDef) -> BuildResult<FunctionDef<'r, 'a>> {
        let decorators = self.decorators(&s.decorator_list)?;
        let async_tok = self.opt_async(s.is_async)?;
        let def = self.expect_tok("def")?;
        let name = self.name()?;
        let type_params = self.opt_type_params(s.type_params.as_deref())?;
        let open = self.expect_tok("(")?;
        let params = self.parameters(&s.parameters, false)?;
        let close = self.expect_tok(")")?;
        let returns = match &s.returns {
            Some(returns) => {
                let arrow = self.expect_tok("->")?;
                Some(make_annotation(arrow, self.expr(returns)?))
            }
            None => None,
        };
        let colon = self.expect_tok(":")?;
        let body = self.block(&s.body)?;
        Ok(make_function_def(
            async_tok,
            def,
            name,
            type_params,
            open,
            Some(params),
            close,
            returns,
            colon,
            body,
        )
        .with_decorators(decorators))
    }

    fn class_def(&mut self, s: &ast::StmtClassDef) -> BuildResult<ClassDef<'r, 'a>> {
        let decorators = self.decorators(&s.decorator_list)?;
        let kw = self.expect_tok("class")?;
        let name = self.name()?;
        let type_params = self.opt_type_params(s.type_params.as_deref())?;
        let args = match &s.arguments {
            Some(arguments) => {
                let lpar = make_lpar(self.expect_tok("(")?);
                let args = self.arguments(arguments)?;
                let rpar = make_rpar(self.expect_tok(")")?);
                Some((lpar, (!args.is_empty()).then_some(args), rpar))
            }
            None => None,
        };
        let colon = self.expect_tok(":")?;
        let body = self.block(&s.body)?;
        let class = make_class_def(kw, name, type_params, args, colon, body)
            .map_err(UnsupportedSyntax::Rejected)?;
        Ok(class.with_decorators(decorators))
    }

    fn parameters(&mut self, p: &ast::Parameters, lambda: bool) -> BuildResult<Parameters<'r, 'a>> {
        let posonly = if p.posonlyargs.is_empty() {
            None
        } else {
            let params = self.params_with_defaults(&p.posonlyargs, lambda)?;
            let tok = self.expect_tok("/")?;
            let comma = self.eat(",").map(make_comma);
            Some((params, ParamSlash { comma, tok }))
        };
        let params = self.params_with_defaults(&p.args, lambda)?;
        let star_etc = if p.vararg.is_none() && p.kwonlyargs.is_empty() && p.kwarg.is_none() {
            None
        } else {
            let star_arg = match &p.vararg {
                Some(vararg) => {
                    let star = self.expect_tok("*")?;
                    let param = self.param(vararg, lambda)?;
                    let param = add_param_default(param, None, self.eat(","));
                    Some(StarArg::Param(Box::new(add_param_star(param, star))))
                }
                None if !p.kwonlyargs.is_empty() => {
                    self.expect_tok("*")?;
                    let comma = make_comma(self.expect_tok(",")?);
                    Some(StarArg::Star(Box::new(ParamStar { comma })))
                }
                None => None,
            };
            let kwonly = self.params_with_defaults(&p.kwonlyargs, lambda)?;
            let kwarg = match &p.kwarg {
                Some(kwarg) => {
                    let star = self.expect_tok("**")?;
                    let param = self.param(kwarg, lambda)?;
                    let param = add_param_default(param, None, self.eat(","));
                    Some(add_param_star(param, star))
                }
                None => None,
            };
            Some(StarEtc(star_arg, kwonly, kwarg))
        };
        Ok(make_parameters(posonly, params, star_etc))
    }

    fn params_with_defaults(
        &mut self,
        params: &[ast::ParameterWithDefault],
        lambda: bool,
    ) -> BuildResult<Vec<Param<'r, 'a>>> {
        params
            .iter()
            .map(|p| {
                let param = self.param(&p.parameter, lambda)?;
                let default = match &p.default {
                    Some(default) => {
                        let eq = make_assign_equal(self.expect_tok("=")?);
                        Some((eq, self.expr(default)?))
                    }
                    None => None,
                };
                Ok(add_param_default(param, default, self.eat(",")))
            })
            .collect()
    }

    fn param(&mut self, p: &ast::Parameter, lambda: bool) -> BuildResult<Param<'r, 'a>> {
        let name = self.name()?;
        let annotation = match &p.annotation {
            Some(annotation) if !lambda => {
                let colon = self.expect_tok(":")?;
                Some(make_annotation(colon, self.expr(annotation)?))
            }
            _ => None,
        };
        Ok(Param {
            name,
            annotation,
            ..Default::default()
        })
    }

    fn opt_type_params(
        &mut self,
        type_params: Option<&ast::TypeParams>,
    ) -> BuildResult<Option<TypeParameters<'r, 'a>>> {
        let Some(type_params) = type_params else {
            return Ok(None);
        };
        let lbrak = make_left_bracket(self.expect_tok("[")?);
        let params = self.comma_separated(&type_params.type_params, |b, p| b.type_param(p))?;
        let rbrak = make_right_bracket(self.expect_tok("]")?);
        Ok(Some(make_type_parameters(lbrak, params, rbrak)))
    }

    fn type_param(&mut self, p: &ast::TypeParam) -> BuildResult<TypeParam<'r, 'a>> {
        Ok(match p {
            ast::TypeParam::TypeVar(t) => {
                let name = self.name()?;
                let bound = match &t.bound {
                    Some(bound) => {
                        let colon = self.expect_tok(":")?;
                        Some(make_type_param_bound(colon, self.expr(bound)?))
                    }
                    None => None,
                };
                let default = self.type_param_default(t.default.as_deref())?;
                make_type_var(name, bound, default)
            }
            ast::TypeParam::TypeVarTuple(t) => {
                let star = self.expect_tok("*")?;
                let name = self.name()?;
                let default = match t.default.as_deref() {
                    Some(ast::Expr::Starred(starred)) => {
                        let eq = make_assign_equal(self.expect_tok("=")?);
                        let star = self.expect_tok("*")?;
                        Some((eq, Some(star), self.expr(&starred.value)?))
                    }
                    Some(default) => {
                        let eq = make_assign_equal(self.expect_tok("=")?);
                        Some((eq, None, self.expr(default)?))
                    }
                    None => None,
                };
                make_type_var_tuple(star, name, default)
            }
            ast::TypeParam::ParamSpec(t) => {
                let star = self.expect_tok("**")?;
                let name = self.name()?;
                let default = self.type_param_default(t.default.as_deref())?;
                make_param_spec(star, name, default)
            }
        })
    }

    fn type_param_default(
        &mut self,
        default: Option<&ast::Expr>,
    ) -> BuildResult<Option<(AssignEqual<'r, 'a>, Expression<'r, 'a>)>> {
        let Some(default) = default else {
            return Ok(None);
        };
        let eq = make_assign_equal(self.expect_tok("=")?);
        Ok(Some((eq, self.expr(default)?)))
    }

    // Match statements

    fn match_stmt(&mut self, s: &ast::StmtMatch) -> BuildResult<Match<'r, 'a>> {
        let kw = self.expect_tok("match")?;
        let subject = self.expr(&s.subject)?;
        let colon = self.expect_tok(":")?;
        self.expect_type(NL)?;
        let indent = self.expect_type(Indent)?;
        let mut cases = Vec::with_capacity(s.cases.len());
        for case in &s.cases {
            let case_tok = self.expect_tok("case")?;
            let pattern = match &case.pattern {
                // Ruff's range of a bracketed sequence starts at its own bracket, even inside
                // redundant parentheses.
                ast::Pattern::MatchSequence(seq)
                    if !self.bracketed(seq.start().to_usize(), seq.end().to_usize()) =>
                {
                    let patterns = self.sequence_elements(&seq.patterns)?;
                    MatchPattern::Sequence(make_list_pattern(None, patterns, None))
                }
                pattern => self.pattern(pattern)?,
            };
            let guard = match &case.guard {
                Some(guard) => {
                    let if_tok = self.expect_tok("if")?;
                    Some((if_tok, self.expr(guard)?))
                }
                None => None,
            };
            let colon = self.expect_tok(":")?;
            let body = self.block(&case.body)?;
            cases.push(make_case(case_tok, pattern, guard, colon, body));
        }
        let dedent = self.expect_type(Dedent)?;
        Ok(make_match(kw, subject, colon, indent, cases, dedent))
    }

    fn pattern(&mut self, p: &ast::Pattern) -> BuildResult<MatchPattern<'r, 'a>> {
        let lpars = self.open_parens(p.start().to_usize())?;
        let pattern = self.nested(|b| b.pattern_inner(p))?;
        if lpars.is_empty() {
            return Ok(pattern);
        }
        let rpars = self.close_parens(lpars.len())?;
        Ok(pattern.with_all_parens(lpars, rpars))
    }

    /// Builds a match value or mapping key. Ruff's range for a complex literal includes any
    /// parentheses around its parts, which CPython rejects, as in `(1)+2j` or `1+(2j)`; the
    /// parentheses around the literal itself have already been consumed by the caller.
    fn match_value(&mut self, e: &ast::Expr) -> BuildResult<Expression<'r, 'a>> {
        if matches!(e, ast::Expr::BinOp(_))
            && self
                .toks
                .get(self.pos..)
                .unwrap_or_default()
                .iter()
                .take_while(|t| t.range.start().to_usize() < e.end().to_usize())
                .any(|t| t.r#type == TokType::Op && matches!(t.string, "(" | ")"))
        {
            return Err(UnsupportedSyntax::Unexpected(
                "parenthesized complex literal part",
            ));
        }
        self.expr(e)
    }

    fn pattern_inner(&mut self, p: &ast::Pattern) -> BuildResult<MatchPattern<'r, 'a>> {
        Ok(match p {
            ast::Pattern::MatchValue(v) => make_match_value(self.match_value(&v.value)?),
            ast::Pattern::MatchSingleton(_) => make_match_singleton(self.name()?),
            ast::Pattern::MatchSequence(seq) => {
                if let Some(lbrak) = self.eat("[") {
                    let patterns = self.sequence_elements(&seq.patterns)?;
                    let rbrak = make_right_bracket(self.expect_tok("]")?);
                    MatchPattern::Sequence(make_list_pattern(
                        Some(make_left_bracket(lbrak)),
                        patterns,
                        Some(rbrak),
                    ))
                } else {
                    let lpar = make_lpar(self.expect_tok("(")?);
                    let patterns = self.sequence_elements(&seq.patterns)?;
                    let rpar = make_rpar(self.expect_tok(")")?);
                    MatchPattern::Sequence(make_tuple_pattern(lpar, patterns, rpar))
                }
            }
            ast::Pattern::MatchMapping(m) => self.mapping_pattern(m)?,
            ast::Pattern::MatchClass(c) => self.class_pattern(c)?,
            ast::Pattern::MatchAs(a) => match (&a.pattern, &a.name) {
                (None, None) => {
                    self.expect_tok("_")?;
                    make_as_pattern(None, None, None)
                }
                (None, Some(_)) => make_as_pattern(None, None, Some(self.name()?)),
                (Some(pattern), Some(_)) => {
                    let pattern = self.pattern(pattern)?;
                    let as_tok = self.expect_tok("as")?;
                    make_as_pattern(Some(pattern), Some(as_tok), Some(self.name()?))
                }
                (Some(_), None) => {
                    return Err(UnsupportedSyntax::Unexpected("as pattern without a name"));
                }
            },
            ast::Pattern::MatchOr(o) => {
                let (first, rest) = o
                    .patterns
                    .split_first()
                    .ok_or(UnsupportedSyntax::Unexpected("empty or pattern"))?;
                let first = self.pattern(first)?;
                let mut tail = Vec::with_capacity(rest.len());
                for p in rest {
                    let bar = self.expect_tok("|")?;
                    tail.push((bar, self.pattern(p)?));
                }
                make_or_pattern(first, tail)
            }
            ast::Pattern::MatchStar(_) => {
                return Err(UnsupportedSyntax::Unexpected("star pattern"));
            }
        })
    }

    fn sequence_elements(
        &mut self,
        patterns: &[ast::Pattern],
    ) -> BuildResult<Vec<StarrableMatchSequenceElement<'r, 'a>>> {
        if patterns.is_empty() {
            return Ok(vec![]);
        }
        self.comma_separated(patterns, |b, p| {
            Ok(match p {
                ast::Pattern::MatchStar(s) => {
                    let star = b.expect_tok("*")?;
                    let name = match &s.name {
                        Some(_) => Some(b.name()?),
                        None => {
                            b.expect_tok("_")?;
                            None
                        }
                    };
                    StarrableMatchSequenceElement::Starred(make_match_star(star, name))
                }
                p => StarrableMatchSequenceElement::Simple(make_match_sequence_element(
                    b.pattern(p)?,
                )),
            })
        })
    }

    fn mapping_pattern(
        &mut self,
        m: &ast::PatternMatchMapping,
    ) -> BuildResult<MatchPattern<'r, 'a>> {
        if m.keys.len() != m.patterns.len() {
            return Err(UnsupportedSyntax::Unexpected("mapping pattern"));
        }
        let lbrace = make_left_brace(self.expect_tok("{")?);
        let mut elements = Vec::with_capacity(m.keys.len());
        let mut el_comma = None;
        for (i, (key, pattern)) in m.keys.iter().zip(&m.patterns).enumerate() {
            if self.offset() < key.start().to_usize() {
                // CPython allows no parentheses around a mapping key, as in `{(1): a}`.
                return Err(UnsupportedSyntax::Unexpected("parenthesized mapping key"));
            }
            let key = self.match_value(key)?;
            let colon = self.expect_tok(":")?;
            let mut element = make_match_mapping_element(key, colon, self.pattern(pattern)?);
            if let Some(comma) = self.eat(",") {
                if i + 1 < m.keys.len() {
                    element = element.with_comma(make_comma(comma));
                } else {
                    el_comma = Some(make_comma(comma));
                }
            }
            elements.push(element);
        }
        let (star, rest, trailing) = if m.rest.is_some() {
            let star = self.expect_tok("**")?;
            let rest = self.name()?;
            (Some(star), Some(rest), self.eat(",").map(make_comma))
        } else {
            (None, None, None)
        };
        let rbrace = make_right_brace(self.expect_tok("}")?);
        Ok(make_match_mapping(
            lbrace, elements, el_comma, star, rest, trailing, rbrace,
        ))
    }

    fn class_pattern(&mut self, c: &ast::PatternMatchClass) -> BuildResult<MatchPattern<'r, 'a>> {
        if self.offset() < c.cls.start().to_usize() {
            // CPython allows no parentheses around a class pattern name, as in `(C)(x)`.
            return Err(UnsupportedSyntax::Unexpected(
                "parenthesized class pattern name",
            ));
        }
        let cls = match self.expr(&c.cls)? {
            Expression::Name(n) => NameOrAttribute::N(n),
            Expression::Attribute(a) => NameOrAttribute::A(a),
            _ => return Err(UnsupportedSyntax::Unexpected("class pattern name")),
        };
        let lpar = self.expect_tok("(")?;
        let patterns = self.comma_list_without_last_comma(&c.arguments.patterns, |b, p| {
            Ok(make_match_sequence_element(b.pattern(p)?))
        })?;
        let pat_comma = if patterns.is_empty() {
            None
        } else {
            self.eat(",").map(make_comma)
        };
        let kwds = self.comma_list_without_last_comma(&c.arguments.keywords, |b, k| {
            let key = b.name()?;
            let eq = b.expect_tok("=")?;
            Ok(make_match_keyword_element(key, eq, b.pattern(&k.pattern)?))
        })?;
        let kwd_comma = if kwds.is_empty() {
            None
        } else {
            self.eat(",").map(make_comma)
        };
        let rpar = self.expect_tok(")")?;
        Ok(make_class_pattern(
            cls, lpar, patterns, pat_comma, kwds, kwd_comma, rpar,
        ))
    }

    /// Builds comma-separated `items`, leaving any comma after the last one unconsumed.
    fn comma_list_without_last_comma<I, T: WithComma<'r, 'a>>(
        &mut self,
        items: &[I],
        mut build: impl FnMut(&mut Self, &I) -> BuildResult<T>,
    ) -> BuildResult<Vec<T>> {
        let mut out = Vec::with_capacity(items.len());
        for (i, item) in items.iter().enumerate() {
            let mut built = build(self, item)?;
            if i + 1 < items.len() {
                built = built.with_comma(make_comma(self.expect_tok(",")?));
            }
            out.push(built);
        }
        Ok(out)
    }

    // Expressions

    fn opt_expr(&mut self, e: Option<&ast::Expr>) -> BuildResult<Option<Expression<'r, 'a>>> {
        e.map(|e| self.expr(e)).transpose()
    }

    /// Consumes the opening parentheses before `start`.
    fn open_parens(&mut self, start: usize) -> BuildResult<Vec<LeftParen<'r, 'a>>> {
        let mut lpars = Vec::new();
        while self.offset() < start {
            lpars.push(make_lpar(self.expect_tok("(")?));
        }
        Ok(lpars)
    }

    fn close_parens(&mut self, count: usize) -> BuildResult<Vec<RightParen<'r, 'a>>> {
        (0..count)
            .map(|_| Ok(make_rpar(self.expect_tok(")")?)))
            .collect()
    }

    fn expr(&mut self, e: &ast::Expr) -> BuildResult<Expression<'r, 'a>> {
        let lpars = self.open_parens(e.start().to_usize())?;
        let expr = self.nested(|b| b.expr_inner(e))?;
        if lpars.is_empty() {
            return Ok(expr);
        }
        let rpars = self.close_parens(lpars.len())?;
        Ok(expr.with_all_parens(lpars, rpars))
    }

    fn element(&mut self, e: &ast::Expr) -> BuildResult<Element<'r, 'a>> {
        Ok(expr_to_element(self.expr(e)?))
    }

    fn assign_target(&mut self, e: &ast::Expr) -> BuildResult<AssignTargetExpression<'r, 'a>> {
        Ok(match self.expr(e)? {
            Expression::Name(n) => AssignTargetExpression::Name(n),
            Expression::Attribute(a) => AssignTargetExpression::Attribute(a),
            Expression::StarredElement(s) => AssignTargetExpression::StarredElement(s),
            Expression::Tuple(t) => AssignTargetExpression::Tuple(t),
            Expression::List(l) => AssignTargetExpression::List(l),
            Expression::Subscript(s) => AssignTargetExpression::Subscript(s),
            _ => return Err(UnsupportedSyntax::Unexpected("assignment target")),
        })
    }

    fn expr_inner(&mut self, e: &ast::Expr) -> BuildResult<Expression<'r, 'a>> {
        Ok(match e {
            ast::Expr::Name(_) | ast::Expr::BooleanLiteral(_) | ast::Expr::NoneLiteral(_) => {
                Expression::Name(Box::new(self.name()?))
            }
            ast::Expr::EllipsisLiteral(_) => {
                self.expect_tok("...")?;
                Expression::Ellipsis(Box::new(Ellipsis {
                    lpar: vec![],
                    rpar: vec![],
                }))
            }
            ast::Expr::NumberLiteral(n) => make_number(self.expect_type(Number)?, &n.value),
            ast::Expr::StringLiteral(_)
            | ast::Expr::BytesLiteral(_)
            | ast::Expr::FString(_)
            | ast::Expr::TString(_) => self.strings(e)?,
            ast::Expr::Attribute(a) => {
                let value = self.expr(&a.value)?;
                let dot = self.expect_tok(".")?;
                Expression::Attribute(Box::new(make_attribute(value, dot, self.name()?)))
            }
            ast::Expr::Call(c) => self.call(c)?,
            ast::Expr::Subscript(s) => {
                let value = self.expr(&s.value)?;
                let lbrak = make_left_bracket(self.expect_tok("[")?);
                let slices = match &*s.slice {
                    ast::Expr::Tuple(t) if !t.parenthesized => {
                        self.comma_separated(&t.elts, |b, e| {
                            Ok(SubscriptElement {
                                slice: b.slice(e)?,
                                comma: None,
                            })
                        })?
                    }
                    slice => vec![SubscriptElement {
                        slice: self.slice(slice)?,
                        comma: None,
                    }],
                };
                let rbrak = make_right_bracket(self.expect_tok("]")?);
                Expression::Subscript(Box::new(make_subscript(value, lbrak, slices, rbrak)))
            }
            ast::Expr::BinOp(b) => {
                let left = self.expr(&b.left)?;
                let op = self.bump();
                let right = self.expr(&b.right)?;
                make_binary_op(left, op, right)
                    .map_err(|_| UnsupportedSyntax::Unexpected("binary operator"))?
            }
            ast::Expr::UnaryOp(u) => {
                let op = self.bump();
                let operand = self.expr(&u.operand)?;
                make_unary_op(op, operand)
                    .map_err(|_| UnsupportedSyntax::Unexpected("unary operator"))?
            }
            ast::Expr::BoolOp(b) => {
                let (first, rest) = b
                    .values
                    .split_first()
                    .ok_or(UnsupportedSyntax::Unexpected("empty boolean operation"))?;
                let first = self.expr(first)?;
                let mut tail = Vec::with_capacity(rest.len());
                for value in rest {
                    let op = self.bump();
                    tail.push((op, self.expr(value)?));
                }
                make_boolean_op(first, tail)
                    .map_err(|_| UnsupportedSyntax::Unexpected("boolean operator"))?
            }
            ast::Expr::Compare(c) => {
                let (first, rest) = c
                    .operands
                    .split_first()
                    .ok_or(UnsupportedSyntax::Unexpected("empty comparison"))?;
                if c.ops.len() != rest.len() {
                    return Err(UnsupportedSyntax::Unexpected("comparison"));
                }
                let first = self.expr(first)?;
                let mut tail = Vec::with_capacity(rest.len());
                for (op, operand) in c.ops.iter().zip(rest) {
                    let first_tok = self.bump();
                    let op = match op {
                        ast::CmpOp::NotIn | ast::CmpOp::IsNot => {
                            make_comparison_operator_2(first_tok, self.bump())
                        }
                        _ => make_comparison_operator(first_tok),
                    }
                    .map_err(|_| UnsupportedSyntax::Unexpected("comparison operator"))?;
                    tail.push((op, self.expr(operand)?));
                }
                make_comparison(first, tail)
            }
            ast::Expr::Named(n) => {
                let target = self.name()?;
                let walrus = self.expect_tok(":=")?;
                let value = self.expr(&n.value)?;
                Expression::NamedExpr(Box::new(make_named_expr(target, walrus, value)))
            }
            ast::Expr::Lambda(l) => {
                let kw = self.expect_tok("lambda")?;
                let params = match &l.parameters {
                    Some(params) => self.parameters(params, true)?,
                    None => Default::default(),
                };
                let colon = self.expect_tok(":")?;
                let body = self.expr(&l.body)?;
                Expression::Lambda(Box::new(make_lambda(kw, params, colon, body)))
            }
            ast::Expr::If(i) => {
                let body = self.expr(&i.body)?;
                let if_tok = self.expect_tok("if")?;
                let test = self.expr(&i.test)?;
                let else_tok = self.expect_tok("else")?;
                let orelse = self.expr(&i.orelse)?;
                Expression::IfExp(Box::new(make_ifexp(body, if_tok, test, else_tok, orelse)))
            }
            ast::Expr::Dict(d) => {
                let lbrace = make_left_brace(self.expect_tok("{")?);
                let elements = if d.items.is_empty() {
                    vec![]
                } else {
                    self.comma_separated(&d.items, |b, item| b.dict_element(item))?
                };
                let rbrace = make_right_brace(self.expect_tok("}")?);
                Expression::Dict(Box::new(make_dict(lbrace, elements, rbrace)))
            }
            ast::Expr::Set(s) => {
                let lbrace = make_left_brace(self.expect_tok("{")?);
                let elements = self.comma_separated(&s.elts, |b, e| b.element(e))?;
                let rbrace = make_right_brace(self.expect_tok("}")?);
                Expression::Set(Box::new(make_set(lbrace, elements, rbrace)))
            }
            ast::Expr::List(l) => {
                let lbrak = make_left_bracket(self.expect_tok("[")?);
                let elements = if l.elts.is_empty() {
                    vec![]
                } else {
                    self.comma_separated(&l.elts, |b, e| b.element(e))?
                };
                let rbrak = make_right_bracket(self.expect_tok("]")?);
                Expression::List(Box::new(make_list(lbrak, elements, rbrak)))
            }
            ast::Expr::Tuple(t) => self.tuple(t)?,
            ast::Expr::ListComp(c) => {
                let lbrak = make_left_bracket(self.expect_tok("[")?);
                let elt = self.expr(&c.elt)?;
                let comp = self.comprehension(&c.generators)?;
                let rbrak = make_right_bracket(self.expect_tok("]")?);
                Expression::ListComp(Box::new(make_list_comp(lbrak, elt, comp, rbrak)))
            }
            ast::Expr::SetComp(c) => {
                let lbrace = make_left_brace(self.expect_tok("{")?);
                let elt = self.expr(&c.elt)?;
                let comp = self.comprehension(&c.generators)?;
                let rbrace = make_right_brace(self.expect_tok("}")?);
                Expression::SetComp(Box::new(make_set_comp(lbrace, elt, comp, rbrace)))
            }
            ast::Expr::DictComp(c) => {
                let lbrace = make_left_brace(self.expect_tok("{")?);
                match &c.key {
                    Some(key) => {
                        let key = self.expr(key)?;
                        let colon = self.expect_tok(":")?;
                        let value = self.expr(&c.value)?;
                        let comp = self.comprehension(&c.generators)?;
                        let rbrace = make_right_brace(self.expect_tok("}")?);
                        Expression::DictComp(Box::new(make_dict_comp(
                            lbrace,
                            (key, colon, value),
                            comp,
                            rbrace,
                        )))
                    }
                    None => {
                        let star = self.expect_tok("**")?;
                        let value = self.expr(&c.value)?;
                        let comp = self.comprehension(&c.generators)?;
                        let rbrace = make_right_brace(self.expect_tok("}")?);
                        Expression::StarredDictComp(Box::new(make_starred_dict_comp(
                            lbrace, star, value, comp, rbrace,
                        )))
                    }
                }
            }
            ast::Expr::Generator(g) if g.parenthesized => {
                let lpar = make_lpar(self.expect_tok("(")?);
                let genexp = self.bare_genexp(g)?;
                let rpar = make_rpar(self.expect_tok(")")?);
                Expression::GeneratorExp(Box::new(genexp.with_parens(lpar, rpar)))
            }
            ast::Expr::Generator(g) => Expression::GeneratorExp(Box::new(self.bare_genexp(g)?)),
            ast::Expr::Await(a) => {
                let kw = self.expect_type(AWAIT)?;
                Expression::Await(Box::new(make_await(kw, self.expr(&a.value)?)))
            }
            ast::Expr::Yield(y) => {
                let kw = self.expect_tok("yield")?;
                let value = self.opt_expr(y.value.as_deref())?;
                Expression::Yield(Box::new(make_yield(kw, None, value)))
            }
            ast::Expr::YieldFrom(y) => {
                let kw = self.expect_tok("yield")?;
                let from = self.expect_tok("from")?;
                let value = self.expr(&y.value)?;
                Expression::Yield(Box::new(make_yield(kw, Some(from), Some(value))))
            }
            ast::Expr::Starred(s) => {
                let star = self.expect_tok("*")?;
                let value = self.element(&s.value)?;
                Expression::StarredElement(Box::new(
                    make_starred_element(star, value).map_err(UnsupportedSyntax::Rejected)?,
                ))
            }
            ast::Expr::Slice(_) | ast::Expr::IpyEscapeCommand(_) => {
                return Err(UnsupportedSyntax::Unexpected("expression"));
            }
        })
    }

    fn tuple(&mut self, t: &ast::ExprTuple) -> BuildResult<Expression<'r, 'a>> {
        if !t.parenthesized {
            let elements = self.comma_separated(&t.elts, |b, e| b.element(e))?;
            return Ok(Expression::Tuple(Box::new(make_tuple(
                elements, None, None,
            ))));
        }
        let lpar = make_lpar(self.expect_tok("(")?);
        if t.elts.is_empty() {
            let rpar = make_rpar(self.expect_tok(")")?);
            return Ok(Expression::Tuple(Box::new(
                Tuple::default().with_parens(lpar, rpar),
            )));
        }
        let elements = self.comma_separated(&t.elts, |b, e| b.element(e))?;
        let rpar = make_rpar(self.expect_tok(")")?);
        Ok(Expression::Tuple(Box::new(make_tuple(
            elements,
            Some(lpar),
            Some(rpar),
        ))))
    }

    fn slice(&mut self, e: &ast::Expr) -> BuildResult<BaseSlice<'r, 'a>> {
        Ok(match e {
            ast::Expr::Slice(s) => {
                let lower = self.opt_expr(s.lower.as_deref())?;
                let first_colon = self.expect_tok(":")?;
                let upper = self.opt_expr(s.upper.as_deref())?;
                let rest = match self.eat(":") {
                    Some(colon) => Some((colon, self.opt_expr(s.step.as_deref())?)),
                    None => None,
                };
                make_slice(lower, first_colon, upper, rest)
            }
            ast::Expr::Starred(s) => {
                let star = self.expect_tok("*")?;
                make_index_from_arg(make_star_arg(star, self.expr(&s.value)?))
            }
            e => make_index(self.expr(e)?),
        })
    }

    fn dict_element(&mut self, item: &ast::DictItem) -> BuildResult<DictElement<'r, 'a>> {
        Ok(match &item.key {
            Some(key) => {
                let key = self.expr(key)?;
                let colon = self.expect_tok(":")?;
                make_dict_element((key, colon, self.expr(&item.value)?))
            }
            None => {
                let star = self.expect_tok("**")?;
                DictElement::Starred(make_double_starred_element(star, self.expr(&item.value)?))
            }
        })
    }

    fn call(&mut self, c: &ast::ExprCall) -> BuildResult<Expression<'r, 'a>> {
        let func = self.expr(&c.func)?;
        if let ([ast::Expr::Generator(g)], []) = (&*c.arguments.args, &*c.arguments.keywords) {
            if !g.parenthesized {
                let lpar = make_lpar(self.expect_tok("(")?);
                let genexp = self.bare_genexp(g)?;
                let rpar = make_rpar(self.expect_tok(")")?);
                return Ok(Expression::Call(Box::new(make_genexp_call(
                    func,
                    genexp.with_parens(lpar, rpar),
                ))));
            }
        }
        let lpar = self.expect_tok("(")?;
        let args = self.arguments(&c.arguments)?;
        let rpar = self.expect_tok(")")?;
        Ok(Expression::Call(Box::new(make_call(
            func, lpar, args, rpar,
        ))))
    }

    fn arguments(&mut self, arguments: &ast::Arguments) -> BuildResult<Vec<Arg<'r, 'a>>> {
        if arguments.is_empty() {
            return Ok(vec![]);
        }
        let count = arguments.len();
        self.comma_separated_with_capacity(arguments.iter_source_order(), count, |b, arg| {
            Ok(match arg {
                ArgOrKeyword::Arg(ast::Expr::Starred(s)) => {
                    let star = b.expect_tok("*")?;
                    make_star_arg(star, b.expr(&s.value)?)
                }
                ArgOrKeyword::Arg(e) => make_arg(b.expr(e)?),
                ArgOrKeyword::Keyword(k) if k.arg.is_some() => {
                    let name = b.name()?;
                    let eq = b.expect_tok("=")?;
                    make_kwarg(name, eq, b.expr(&k.value)?)
                }
                ArgOrKeyword::Keyword(k) => {
                    let star = b.expect_tok("**")?;
                    make_star_arg(star, b.expr(&k.value)?)
                }
            })
        })
    }

    fn bare_genexp(&mut self, g: &ast::ExprGenerator) -> BuildResult<GeneratorExp<'r, 'a>> {
        let elt = self.expr(&g.elt)?;
        Ok(make_bare_genexp(elt, self.comprehension(&g.generators)?))
    }

    fn comprehension(&mut self, generators: &[ast::Comprehension]) -> BuildResult<CompFor<'r, 'a>> {
        let mut fors = Vec::with_capacity(generators.len());
        for c in generators {
            let async_tok = self.opt_async(c.is_async)?;
            let for_tok = self.expect_tok("for")?;
            let target = self.assign_target(&c.target)?;
            let in_tok = self.expect_tok("in")?;
            let iter = self.expr(&c.iter)?;
            let mut ifs = Vec::with_capacity(c.ifs.len());
            for test in &c.ifs {
                let if_tok = self.expect_tok("if")?;
                ifs.push(make_comp_if(if_tok, self.expr(test)?));
            }
            fors.push(make_for_if(async_tok, for_tok, target, in_tok, iter, ifs));
        }
        merge_comp_fors(fors).map_err(UnsupportedSyntax::Rejected)
    }

    // Strings

    fn strings(&mut self, e: &ast::Expr) -> BuildResult<Expression<'r, 'a>> {
        let mut fstrings = match e {
            ast::Expr::FString(f) => Some(f.value.iter().filter_map(|p| match p {
                FStringPartRef::FString(f) => Some(f),
                FStringPartRef::Literal(_) => None,
            })),
            _ => None,
        };
        let mut tstrings = match e {
            ast::Expr::TString(t) => t.value.as_slice().iter(),
            _ => [].iter(),
        };
        let mut next_part = |b: &mut Self| -> BuildResult<String<'r, 'a>> {
            Ok(match b.peek().r#type {
                STRING => make_string(b.bump()),
                FStringStart => {
                    let f = fstrings
                        .as_mut()
                        .and_then(|fstrings| fstrings.next())
                        .ok_or(UnsupportedSyntax::Unexpected("f-string"))?;
                    String::Formatted(b.fstring(f)?)
                }
                TStringStart => {
                    let t = tstrings
                        .next()
                        .ok_or(UnsupportedSyntax::Unexpected("t-string"))?;
                    String::Templated(b.tstring(t)?)
                }
                _ => return Err(UnsupportedSyntax::Unexpected("string part")),
            })
        };
        let end = e.end().to_usize();
        let first = next_part(self)?;
        if self.offset() >= end {
            // Most literals are not concatenated, so they need no vector of parts.
            return Ok(first.into());
        }
        let mut parts = vec![(first, self.peek())];
        while self.offset() < end {
            let part = next_part(self)?;
            parts.push((part, self.peek()));
        }
        Ok(make_strings(parts)
            .map_err(UnsupportedSyntax::Rejected)?
            .into())
    }

    fn fstring(&mut self, f: &ast::FString) -> BuildResult<FormattedString<'r, 'a>> {
        let start = self.expect_type(FStringStart)?;
        let parts = self.fstring_parts(&f.elements)?;
        let end = self.expect_type(FStringEnd)?;
        Ok(make_fstring(start.string, parts, end.string))
    }

    fn fstring_parts(
        &mut self,
        elements: &[InterpolatedStringElement],
    ) -> BuildResult<Vec<FormattedStringContent<'r, 'a>>> {
        let mut interpolations = interpolations(elements);
        let mut parts = Vec::with_capacity(elements.len());
        loop {
            if self.peek().r#type == FStringString {
                parts.push(FormattedStringContent::Text(make_fstringtext(
                    self.bump().string,
                )));
            } else if self.at("{") {
                let i = interpolations
                    .next()
                    .ok_or(UnsupportedSyntax::Unexpected("f-string field"))?;
                let lbrace = self.bump();
                let (expression, eq, conversion) = self.interpolation_head(i)?;
                let spec = match &i.format_spec {
                    Some(spec) => {
                        let colon = self.expect_tok(":")?;
                        // Format specs nest without nesting an expression.
                        Some((colon, self.nested(|b| b.fstring_parts(&spec.elements))?))
                    }
                    None => None,
                };
                let rbrace = self.expect_tok("}")?;
                parts.push(FormattedStringContent::Expression(Box::new(
                    make_fstring_expression(lbrace, expression, eq, conversion, spec, rbrace),
                )));
            } else {
                return Ok(parts);
            }
        }
    }

    fn tstring(&mut self, t: &ast::TString) -> BuildResult<TemplatedString<'r, 'a>> {
        let start = self.expect_type(TStringStart)?;
        let parts = self.tstring_parts(&t.elements)?;
        let end = self.expect_type(TStringEnd)?;
        Ok(make_tstring(start.string, parts, end.string))
    }

    fn tstring_parts(
        &mut self,
        elements: &[InterpolatedStringElement],
    ) -> BuildResult<Vec<TemplatedStringContent<'r, 'a>>> {
        let mut interpolations = interpolations(elements);
        let mut parts = Vec::with_capacity(elements.len());
        loop {
            if self.peek().r#type == TStringString {
                parts.push(TemplatedStringContent::Text(make_tstringtext(
                    self.bump().string,
                )));
            } else if self.at("{") {
                let i = interpolations
                    .next()
                    .ok_or(UnsupportedSyntax::Unexpected("t-string field"))?;
                let lbrace = self.bump();
                let (expression, eq, conversion) = self.interpolation_head(i)?;
                let spec = match &i.format_spec {
                    Some(spec) => {
                        let colon = self.expect_tok(":")?;
                        Some((colon, self.nested(|b| b.tstring_parts(&spec.elements))?))
                    }
                    None => None,
                };
                let rbrace = self.expect_tok("}")?;
                parts.push(TemplatedStringContent::Expression(Box::new(
                    make_tstring_expression(lbrace, expression, eq, conversion, spec, rbrace),
                )));
            } else {
                return Ok(parts);
            }
        }
    }

    /// The expression, `=` and conversion of a replacement field.
    #[expect(
        clippy::type_complexity,
        reason = "mirrors the arguments of make_fstring_expression"
    )]
    fn interpolation_head(
        &mut self,
        i: &ast::InterpolatedElement,
    ) -> BuildResult<(
        Expression<'r, 'a>,
        Option<TokenRef<'r, 'a>>,
        Option<(TokenRef<'r, 'a>, &'a str)>,
    )> {
        let expression = self.expr(&i.expression)?;
        let eq = if i.debug_text.is_some() {
            Some(self.expect_tok("=")?)
        } else {
            None
        };
        let conversion = if i.conversion == ast::ConversionFlag::None {
            None
        } else {
            let bang = self.expect_tok("!")?;
            Some((bang, self.expect_type(NameTok)?.string))
        };
        Ok((expression, eq, conversion))
    }
}

fn interpolations(
    elements: &[InterpolatedStringElement],
) -> impl Iterator<Item = &ast::InterpolatedElement> {
    elements.iter().filter_map(|e| match e {
        InterpolatedStringElement::Interpolation(i) => Some(i),
        InterpolatedStringElement::Literal(_) => None,
    })
}
