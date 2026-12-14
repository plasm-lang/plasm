use std::fmt::{Display, Formatter, Result};

use super::ast::{
    AST, Alias, Argument, BinaryExpr, CallArgument, Expr, ExternalFunction,
    FieldAccess, Function, FunctionCall, FunctionSignature, IndexAccess,
    InternalFunction, Item, Literal, MethodCall, NamedType, Place, Statement,
    StructField, StructLiteralExpr, StructLiteralField, StructType,
    TupleLiteralExpr, TupleType, Type, TypeDefinition, UnaryExpr, UnaryOp,
    VariableDeclaration,
};

impl Display for AST {
    fn fmt(&self, f: &mut Formatter<'_>) -> Result {
        for (i, item) in self.items.iter().enumerate() {
            if i == self.items.len() - 1 {
                write!(f, "{item}")?;
            } else {
                writeln!(f, "{item}")?;
            }
        }
        Ok(())
    }
}

impl Display for Item {
    fn fmt(&self, f: &mut Formatter<'_>) -> Result {
        match self {
            Item::Function(func) => write!(f, "{func}"),
            Item::TypeDefinition(ty_def) => write!(f, "{ty_def}"),
            Item::Alias(alias) => write!(f, "{alias}"),
        }
    }
}

impl Display for Alias {
    fn fmt(&self, f: &mut Formatter<'_>) -> Result {
        writeln!(f, "alias {} = {}", self.name, self.ty)
    }
}

impl Display for TypeDefinition {
    fn fmt(&self, f: &mut Formatter<'_>) -> Result {
        if let Some(generic_params) = &self.generic_params {
            write!(f, "type {}[", self.name)?;
            for (i, param) in generic_params.node.iter().enumerate() {
                if i > 0 {
                    write!(f, ", ")?;
                }
                write!(f, "{}", param.node.name)?;
            }
            writeln!(f, "] = {}", self.ty)
        } else {
            writeln!(f, "type {} = {}", self.name, self.ty)
        }
    }
}

impl Display for Function {
    fn fmt(&self, f: &mut Formatter<'_>) -> Result {
        match self {
            Function::External(func) => write!(f, "{func}"),
            Function::Internal(func) => write!(f, "{func}"),
        }
    }
}

impl Display for ExternalFunction {
    fn fmt(&self, f: &mut Formatter<'_>) -> Result {
        writeln!(f, "{}", self.signature)
    }
}

impl Display for InternalFunction {
    fn fmt(&self, f: &mut Formatter<'_>) -> Result {
        write!(f, "{}", self.signature)?;

        if self.body.is_empty() {
            return writeln!(f, " {{}}");
        }

        writeln!(f, " {{")?;
        for stmt in &self.body {
            write!(f, "{}", Indent::new(&stmt.node))?;
        }
        writeln!(f, "}}")
    }
}

impl Display for FunctionSignature {
    fn fmt(&self, f: &mut Formatter<'_>) -> Result {
        write!(f, "fn ")?;
        if let Some(associated_type) = &self.associated_type {
            write!(f, "{}.{}(", associated_type, self.name)?;
        } else {
            write!(f, "{}(", self.name)?;
        }
        for (i, arg) in self.args.iter().enumerate() {
            if i > 0 {
                write!(f, ", ")?;
            }
            write!(f, "{arg}")?;
        }
        write!(f, ")")?;
        if let Some(ret_type) = &self.return_type {
            write!(f, " -> {ret_type}")?;
        }
        Ok(())
    }
}

impl Display for Argument {
    fn fmt(&self, f: &mut Formatter<'_>) -> Result {
        write!(f, "{}: {}", self.name, self.ty)
    }
}

impl Display for Type {
    fn fmt(&self, f: &mut Formatter<'_>) -> Result {
        match self {
            Type::Primitive(primitive_type) => write!(f, "{primitive_type}"),
            Type::Struct(struct_type) => {
                write!(f, "{}", Indent::new(struct_type).with_indent(0))
            }
            Type::Tuple(tuple_type) => {
                write!(f, "{}", Indent::new(tuple_type).with_indent(0))
            }
            Type::Named(name) => write!(f, "{name}"),
        }
    }
}

impl Display for Literal {
    fn fmt(&self, f: &mut Formatter<'_>) -> Result {
        match self {
            Literal::Void => write!(f, "Void"),
            Literal::Bool(value) => write!(f, "{value}"),
            Literal::Integer(value) => write!(f, "{value}"),
            Literal::Float(spanned) => write!(f, "{spanned}"),
        }
    }
}

impl Display for NamedType {
    fn fmt(&self, f: &mut Formatter<'_>) -> Result {
        write!(f, "{}", self.name)?;
        if let Some(generic_params) = &self.generic_params {
            write!(f, "[")?;
            for (i, param) in generic_params.node.iter().enumerate() {
                if i > 0 {
                    write!(f, ", ")?;
                }
                write!(f, "{}", param.node.name)?;
            }
            write!(f, "]")?;
        }
        Ok(())
    }
}

/// A helper struct to display nodes with indentation
struct Indent<'a, T> {
    node: &'a T,
    indent: usize,
}

impl<'a, T> Indent<'a, T> {
    fn new(node: &'a T) -> Self {
        Self { node, indent: 1 }
    }

    fn with_indent(self, indent: usize) -> Self {
        Self { indent, ..self }
    }
}

fn write_indent(f: &mut Formatter<'_>, depth: usize) -> Result {
    for _ in 0..depth {
        f.write_str("    ")?;
    }
    Ok(())
}

// Nodes with indentation (always have indent)

impl<'a> Display for Indent<'a, Type> {
    fn fmt(&self, f: &mut Formatter<'_>) -> Result {
        match self.node {
            Type::Primitive(p) => write!(f, "{p}"),
            Type::Struct(s) => {
                write!(f, "{}", Indent::new(s).with_indent(self.indent))
            }
            Type::Tuple(t) => {
                write!(f, "{}", Indent::new(t).with_indent(self.indent))
            }
            Type::Named(name) => write!(f, "{name}"),
        }
    }
}

impl<'a> Display for Indent<'a, StructType> {
    fn fmt(&self, f: &mut Formatter<'_>) -> Result {
        if self.node.fields.is_empty() {
            return write!(f, "struct {{}}");
        }

        writeln!(f, "struct {{")?;
        for field in &self.node.fields {
            writeln!(
                f,
                "{}",
                Indent::new(&field.node).with_indent(self.indent + 1)
            )?;
        }
        write_indent(f, self.indent)?;
        write!(f, "}}")
    }
}

impl<'a> Display for Indent<'a, TupleType> {
    fn fmt(&self, f: &mut Formatter<'_>) -> Result {
        write!(f, "(")?;
        for (i, ty) in self.node.0.iter().enumerate() {
            if i > 0 {
                write!(f, ", ")?;
            }
            write!(f, "{}", Indent::new(&ty.node).with_indent(self.indent))?;
        }
        write!(f, ")")
    }
}

impl<'a> Display for Indent<'a, StructField> {
    fn fmt(&self, f: &mut Formatter<'_>) -> Result {
        write_indent(f, self.indent)?;
        write!(
            f,
            "{}: {},",
            self.node.name,
            Indent::new(&self.node.ty.node).with_indent(self.indent)
        )
    }
}

impl<'a> Display for Indent<'a, Statement> {
    fn fmt(&self, f: &mut Formatter<'_>) -> Result {
        use super::ast::Statement::*;
        match self.node {
            VariableDeclaration(v) => {
                write_indent(f, self.indent)?;
                writeln!(f, "{}", Indent::new(v).with_indent(self.indent))
            }
            Expr(e) => {
                write_indent(f, self.indent)?;
                write!(f, "{}", Indent::new(e).with_indent(self.indent))?;
                writeln!(f)
            }
            Assignment(place, expr) => {
                write_indent(f, self.indent)?;
                write!(
                    f,
                    "{} = {}",
                    Indent::new(&place.node).with_indent(self.indent),
                    Indent::new(&expr.node).with_indent(self.indent)
                )?;
                writeln!(f)
            }
            Return(Some(e)) => {
                write_indent(f, self.indent)?;
                writeln!(
                    f,
                    "return {}",
                    Indent::new(&e.node).with_indent(self.indent)
                )
            }
            Return(None) => {
                write_indent(f, self.indent)?;
                writeln!(f, "return")
            }
        }
    }
}

impl<'a> Display for Indent<'a, VariableDeclaration> {
    fn fmt(&self, f: &mut Formatter<'_>) -> Result {
        if let Some(ty) = &self.node.ty {
            write!(
                f,
                "let {}: {} = {}",
                self.node.name,
                ty,
                Indent::new(&self.node.value.node).with_indent(self.indent)
            )
        } else {
            write!(
                f,
                "let {} = {}",
                self.node.name,
                Indent::new(&self.node.value.node).with_indent(self.indent)
            )
        }
    }
}

impl<'a> Display for Indent<'a, FunctionCall> {
    fn fmt(&self, f: &mut Formatter<'_>) -> Result {
        write!(f, "{}(", self.node.name)?;
        for (i, arg) in self.node.args.iter().enumerate() {
            if i > 0 {
                write!(f, ", ")?;
            }
            write!(f, "{}", Indent::new(arg).with_indent(self.indent))?;
        }
        write!(f, ")")
    }
}

impl<'a> Display for Indent<'a, CallArgument> {
    fn fmt(&self, f: &mut Formatter<'_>) -> Result {
        if let Some(name) = &self.node.name {
            write!(
                f,
                "{}: {}",
                name,
                Indent::new(&self.node.value.node).with_indent(self.indent)
            )
        } else {
            write!(
                f,
                "{}",
                Indent::new(&self.node.value.node).with_indent(self.indent)
            )
        }
    }
}

impl<'a> Display for Indent<'a, Expr> {
    fn fmt(&self, f: &mut Formatter<'_>) -> Result {
        use super::ast::Expr::*;
        match self.node {
            Literal(l) => write!(f, "{l}"),
            Variable(n) => write!(f, "{n}"),
            FunctionCall(fc) => {
                write!(f, "{}", Indent::new(fc).with_indent(self.indent))
            }
            Unary(u) => {
                write!(f, "{}", Indent::new(u).with_indent(self.indent))
            }
            Binary(b) => {
                write!(f, "{}", Indent::new(b).with_indent(self.indent))
            }
            Block(stmts) => {
                if stmts.is_empty() {
                    return write!(f, "{{}}");
                }
                writeln!(f, "{{")?;
                for s in stmts {
                    write!(
                        f,
                        "{}",
                        Indent::new(&s.node).with_indent(self.indent + 1)
                    )?;
                }
                write_indent(f, self.indent)?;
                write!(f, "}}")
            }
            StructLiteral(lit) => {
                write!(f, "{}", Indent::new(lit).with_indent(self.indent))
            }
            TupleLiteral(lit) => {
                write!(f, "{}", Indent::new(lit).with_indent(self.indent))
            }
            FieldAccess(fa) => {
                write!(f, "{}", Indent::new(fa).with_indent(self.indent))
            }
            IndexAccess(ia) => {
                write!(f, "{}", Indent::new(ia).with_indent(self.indent))
            }
            MethodCall(mc) => {
                write!(f, "{}", Indent::new(mc).with_indent(self.indent))
            }
        }
    }
}

impl<'a> Display for Indent<'a, StructLiteralExpr> {
    fn fmt(&self, f: &mut Formatter<'_>) -> Result {
        if self.node.fields.is_empty() {
            return write!(f, "{{}}");
        }

        writeln!(f, "{{")?;
        for field in &self.node.fields {
            writeln!(
                f,
                "{}",
                Indent::new(&field.node).with_indent(self.indent + 1)
            )?;
        }
        write_indent(f, self.indent)?;
        write!(f, "}}")
    }
}

impl<'a> Display for Indent<'a, StructLiteralField> {
    fn fmt(&self, f: &mut Formatter<'_>) -> Result {
        write_indent(f, self.indent)?;
        write!(
            f,
            "{}: {},",
            self.node.name,
            Indent::new(&self.node.value.node).with_indent(self.indent)
        )
    }
}

impl<'a> Display for Indent<'a, TupleLiteralExpr> {
    fn fmt(&self, f: &mut Formatter<'_>) -> Result {
        write!(f, "(")?;

        if self.node.0.is_empty() {
            return write!(f, ")");
        }

        if self.node.0.len() == 1 {
            return write!(
                f,
                "{},)",
                Indent::new(&self.node.0[0].node).with_indent(self.indent)
            );
        }

        for (i, expr) in self.node.0.iter().enumerate() {
            if i > 0 {
                write!(f, ", ")?;
            }
            write!(f, "{}", Indent::new(&expr.node).with_indent(self.indent))?;
        }
        write!(f, ")")
    }
}

impl<'a> Display for Indent<'a, UnaryExpr> {
    fn fmt(&self, f: &mut Formatter<'_>) -> Result {
        let op_str = match self.node.op {
            UnaryOp::Negate => "-",
            UnaryOp::Not => "!",
            UnaryOp::BitNot => "~",
        };
        write!(
            f,
            "{}{}",
            op_str,
            Indent::new(&self.node.expr.node).with_indent(self.indent)
        )
    }
}

impl<'a> Display for Indent<'a, BinaryExpr> {
    fn fmt(&self, f: &mut Formatter<'_>) -> Result {
        write!(
            f,
            "({} {} {})",
            Indent::new(&self.node.left.node).with_indent(self.indent),
            self.node.op,
            Indent::new(&self.node.right.node).with_indent(self.indent)
        )
    }
}

impl<'a> Display for Indent<'a, FieldAccess> {
    fn fmt(&self, f: &mut Formatter<'_>) -> Result {
        write!(
            f,
            "{}.{}",
            Indent::new(&self.node.base.node).with_indent(self.indent),
            self.node.field_name,
        )
    }
}

impl<'a> Display for Indent<'a, IndexAccess> {
    fn fmt(&self, f: &mut Formatter<'_>) -> Result {
        write!(
            f,
            "{}.{}",
            Indent::new(&self.node.base.node).with_indent(self.indent),
            self.node.index,
        )
    }
}

impl<'a> Display for Indent<'a, MethodCall> {
    fn fmt(&self, f: &mut Formatter<'_>) -> Result {
        write!(
            f,
            "{}.{}(",
            Indent::new(&self.node.base.node).with_indent(self.indent),
            self.node.method_name,
        )?;
        for (i, arg) in self.node.args.iter().enumerate() {
            if i > 0 {
                write!(f, ", ")?;
            }
            write!(
                f,
                "{}",
                Indent::new(&arg.value.node).with_indent(self.indent)
            )?;
        }
        write!(f, ")")
    }
}

impl<'a> Display for Indent<'a, Place> {
    fn fmt(&self, f: &mut Formatter<'_>) -> Result {
        match self.node {
            Place::Variable(name) => write!(f, "{name}"),
            Place::Field { base, field_name } => {
                write!(
                    f,
                    "{}.{}",
                    Indent::new(&base.node).with_indent(self.indent),
                    field_name
                )
            }
            Place::Index { base, index } => {
                write!(
                    f,
                    "{}.{}",
                    Indent::new(&base.node).with_indent(self.indent),
                    index
                )
            }
        }
    }
}
