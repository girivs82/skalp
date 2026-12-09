//! Const Expression Evaluator
//!
//! Evaluates compile-time constant expressions for monomorphization

// Stack growth constants for deeply recursive const evaluation
// Red zone: minimum stack space before growing (256KB)
const STACK_RED_ZONE: usize = 256 * 1024;
// Stack size: how much to grow by when needed (8MB)
const STACK_GROW_SIZE: usize = 8 * 1024 * 1024;

use crate::hir::{
    ConstantId, HirBinaryOp, HirEnumType, HirExpression, HirFunction, HirLiteral, HirStatement,
    HirType, HirUnaryOp,
};
use indexmap::IndexMap;

/// Const expression evaluation result
#[derive(Debug, Clone)]
pub enum ConstValue {
    /// Natural number (usize)
    Nat(usize),
    /// Integer
    Int(i64),
    /// Boolean
    Bool(bool),
    /// String
    String(String),
    /// Floating-point
    Float(f64),
    /// Float format descriptor
    FloatFormat(FloatFormatValue),
    /// Struct value (field name -> value)
    Struct(IndexMap<String, ConstValue>),
}

/// Float format constant value
#[derive(Debug, Clone)]
pub struct FloatFormatValue {
    pub total_bits: usize,
    pub exponent_bits: usize,
    pub mantissa_bits: usize,
    pub bias: i64,
    pub name: String,
}

// Manual PartialEq for ConstValue (to handle Float)
impl PartialEq for ConstValue {
    fn eq(&self, other: &Self) -> bool {
        match (self, other) {
            (ConstValue::Nat(a), ConstValue::Nat(b)) => a == b,
            (ConstValue::Int(a), ConstValue::Int(b)) => a == b,
            (ConstValue::Bool(a), ConstValue::Bool(b)) => a == b,
            (ConstValue::String(a), ConstValue::String(b)) => a == b,
            (ConstValue::Float(a), ConstValue::Float(b)) => a.to_bits() == b.to_bits(),
            (ConstValue::FloatFormat(a), ConstValue::FloatFormat(b)) => a == b,
            (ConstValue::Struct(a), ConstValue::Struct(b)) => {
                // Compare struct fields (simplified)
                a.len() == b.len()
            }
            _ => false,
        }
    }
}

impl Eq for ConstValue {}

impl PartialEq for FloatFormatValue {
    fn eq(&self, other: &Self) -> bool {
        self.total_bits == other.total_bits
            && self.exponent_bits == other.exponent_bits
            && self.mantissa_bits == other.mantissa_bits
            && self.bias == other.bias
    }
}

impl Eq for FloatFormatValue {}

impl ConstValue {
    /// Convert to usize (for array sizes, etc.)
    pub fn as_nat(&self) -> Option<usize> {
        match self {
            ConstValue::Nat(n) => Some(*n),
            ConstValue::Int(i) if *i >= 0 => Some(*i as usize),
            _ => None,
        }
    }

    /// Convert to i64
    pub fn as_int(&self) -> Option<i64> {
        match self {
            ConstValue::Int(i) => Some(*i),
            ConstValue::Nat(n) => Some(*n as i64),
            _ => None,
        }
    }

    /// Convert to bool
    pub fn as_bool(&self) -> Option<bool> {
        match self {
            ConstValue::Bool(b) => Some(*b),
            _ => None,
        }
    }

    /// Convert to string
    pub fn as_string(&self) -> Option<&str> {
        match self {
            ConstValue::String(s) => Some(s),
            _ => None,
        }
    }
}

/// Built-in const function
type BuiltinConstFn = fn(&[ConstValue]) -> Result<ConstValue, EvalError>;

/// Const expression evaluator
pub struct ConstEvaluator {
    /// Symbol table for const bindings (parameter name -> value)
    const_bindings: IndexMap<String, ConstValue>,
    /// Built-in const functions
    builtin_fns: IndexMap<String, BuiltinConstFn>,
    /// User-defined const functions
    user_fns: IndexMap<String, HirFunction>,
    /// Constant definitions (ID -> value expression)
    constants: IndexMap<ConstantId, HirExpression>,
    /// Named constant definitions (name -> value expression)
    /// Used for resolving const identifiers in generic arguments
    named_constants: IndexMap<String, HirExpression>,
    /// Enum definitions (enum name -> enum type with variants)
    enums: IndexMap<String, HirEnumType>,
    /// Recursion depth (for preventing infinite recursion)
    recursion_depth: usize,
}

/// Constant tables saved by [`ConstEvaluator::save_constants`].
#[derive(Debug, Clone)]
pub struct SavedConstants {
    constants: IndexMap<ConstantId, HirExpression>,
    named_constants: IndexMap<String, HirExpression>,
}

/// Evaluation error
#[derive(Debug, Clone)]
pub enum EvalError {
    /// Expression is not constant
    NotConstant(String),
    /// Undefined symbol
    UndefinedSymbol(String),
    /// Type mismatch
    TypeMismatch(String),
    /// Division by zero
    DivisionByZero,
    /// Function not found
    FunctionNotFound(String),
    /// Invalid argument count
    InvalidArgCount { expected: usize, got: usize },
    /// Field not found
    FieldNotFound(String),
    /// Recursion limit exceeded
    RecursionLimitExceeded,
    /// Non-const function cannot be evaluated at compile time
    NonConstFunction(String),
    /// Arithmetic overflow
    Overflow(String),
}

impl ConstEvaluator {
    /// Create a new const evaluator
    pub fn new() -> Self {
        let mut builtin_fns: IndexMap<String, BuiltinConstFn> = IndexMap::new();

        // Register built-in functions
        // Logarithmic & Exponential
        builtin_fns.insert("clog2".to_string(), builtin_clog2 as BuiltinConstFn);
        builtin_fns.insert("pow2".to_string(), builtin_pow2 as BuiltinConstFn);
        builtin_fns.insert("pow".to_string(), builtin_pow as BuiltinConstFn);

        // Bit Manipulation
        builtin_fns.insert("popcount".to_string(), builtin_popcount as BuiltinConstFn);
        builtin_fns.insert("clz".to_string(), builtin_clz as BuiltinConstFn);
        builtin_fns.insert("ctz".to_string(), builtin_ctz as BuiltinConstFn);
        builtin_fns.insert(
            "reverse_bits".to_string(),
            builtin_reverse_bits as BuiltinConstFn,
        );
        builtin_fns.insert(
            "is_power_of_2".to_string(),
            builtin_is_power_of_2 as BuiltinConstFn,
        );

        // Arithmetic
        builtin_fns.insert("max".to_string(), builtin_max as BuiltinConstFn);
        builtin_fns.insert("min".to_string(), builtin_min as BuiltinConstFn);
        builtin_fns.insert("abs".to_string(), builtin_abs as BuiltinConstFn);
        builtin_fns.insert("gcd".to_string(), builtin_gcd as BuiltinConstFn);
        builtin_fns.insert("lcm".to_string(), builtin_lcm as BuiltinConstFn);

        // VHDL math functions (IEEE.MATH_REAL compatible)
        builtin_fns.insert("log2".to_string(), builtin_log2 as BuiltinConstFn);
        builtin_fns.insert("ceil".to_string(), builtin_ceil as BuiltinConstFn);
        builtin_fns.insert("floor".to_string(), builtin_floor as BuiltinConstFn);
        builtin_fns.insert("real".to_string(), builtin_real as BuiltinConstFn);
        builtin_fns.insert("integer".to_string(), builtin_integer as BuiltinConstFn);

        // Gray Code
        builtin_fns.insert(
            "gray_encode".to_string(),
            builtin_gray_encode as BuiltinConstFn,
        );
        builtin_fns.insert(
            "gray_decode".to_string(),
            builtin_gray_decode as BuiltinConstFn,
        );

        Self {
            const_bindings: IndexMap::new(),
            builtin_fns,
            user_fns: IndexMap::new(),
            constants: IndexMap::new(),
            named_constants: IndexMap::new(),
            enums: IndexMap::new(),
            recursion_depth: 0,
        }
    }

    /// Bind a const parameter to a value
    pub fn bind(&mut self, name: String, value: ConstValue) {
        self.const_bindings.insert(name, value);
    }

    /// Bind multiple const parameters
    pub fn bind_all(&mut self, bindings: IndexMap<String, ConstValue>) {
        self.const_bindings.extend(bindings);
    }

    /// Unbind a const parameter
    pub fn unbind(&mut self, name: &str) {
        self.const_bindings.shift_remove(name);
    }

    /// Look up a const binding by name
    pub fn get_binding(&self, name: &str) -> Option<&ConstValue> {
        self.const_bindings.get(name)
    }

    /// Register a user-defined const function
    pub fn register_function(&mut self, func: HirFunction) {
        if func.is_const {
            self.user_fns.insert(func.name.clone(), func);
        }
    }

    /// Register multiple user-defined const functions
    pub fn register_functions(&mut self, funcs: &[HirFunction]) {
        for func in funcs {
            self.register_function(func.clone());
        }
    }

    /// Register a constant definition by ID
    pub fn register_constant(&mut self, id: ConstantId, value_expr: HirExpression) {
        self.constants.insert(id, value_expr);
    }

    /// Register a named constant definition (for resolving const identifiers in generic args)
    pub fn register_named_constant(&mut self, name: String, value_expr: HirExpression) {
        self.named_constants.insert(name, value_expr);
    }

    /// Register multiple constant definitions
    pub fn register_constants(&mut self, consts: &[crate::hir::HirConstant]) {
        for const_decl in consts {
            self.constants
                .insert(const_decl.id, const_decl.value.clone());
            // Also register by name for identifier resolution in generic args
            self.named_constants
                .insert(const_decl.name.clone(), const_decl.value.clone());
        }
    }

    /// Save the constant tables, to put back with [`Self::restore_constants`]
    /// after registering another HIR's constants over a region (constant ids
    /// are only meaningful in the HIR that minted them).
    pub fn save_constants(&self) -> SavedConstants {
        SavedConstants {
            constants: self.constants.clone(),
            named_constants: self.named_constants.clone(),
        }
    }

    /// Put back constant tables saved with [`Self::save_constants`].
    pub fn restore_constants(&mut self, saved: SavedConstants) {
        self.constants = saved.constants;
        self.named_constants = saved.named_constants;
    }

    /// Register an enum definition for variant lookups
    pub fn register_enum(&mut self, enum_type: HirEnumType) {
        self.enums.insert(enum_type.name.clone(), enum_type);
    }

    /// Register multiple enum definitions
    pub fn register_enums(&mut self, enums: &[HirEnumType]) {
        for enum_type in enums {
            self.register_enum(enum_type.clone());
        }
    }

    /// Evaluate a const expression
    ///
    /// This wrapper ensures we have enough stack space for deeply recursive evaluation.
    pub fn eval(&mut self, expr: &HirExpression) -> Result<ConstValue, EvalError> {
        stacker::maybe_grow(STACK_RED_ZONE, STACK_GROW_SIZE, || self.eval_impl(expr))
    }

    /// Implementation of const expression evaluation
    fn eval_impl(&mut self, expr: &HirExpression) -> Result<ConstValue, EvalError> {
        // Check recursion depth
        const MAX_RECURSION_DEPTH: usize = 100;
        if self.recursion_depth >= MAX_RECURSION_DEPTH {
            return Err(EvalError::RecursionLimitExceeded);
        }
        match expr {
            // Literals are trivially constant
            HirExpression::Literal(lit) => self.eval_literal(lit),

            // Generic parameter reference - look up in bindings first, then named constants
            HirExpression::GenericParam(name) => {
                // First check const_bindings (for generic params during monomorphization)
                if let Some(value) = self.const_bindings.get(name) {
                    return Ok(value.clone());
                }
                // Then check named_constants (for `const WIDTH: nat = 32` declarations)
                if let Some(value_expr) = self.named_constants.get(name).cloned() {
                    return self.eval(&value_expr);
                }
                Err(EvalError::UndefinedSymbol(name.clone()))
            }

            // Constant reference - look up constant value and recursively evaluate
            HirExpression::Constant(id) => {
                if let Some(value_expr) = self.constants.get(id).cloned() {
                    // Recursively evaluate the constant's value expression
                    self.eval(&value_expr)
                } else {
                    Err(EvalError::UndefinedSymbol(format!(
                        "Constant ID {:?} not found",
                        id
                    )))
                }
            }

            // Binary operations
            HirExpression::Binary(bin) => self.eval_binary(bin),

            // Unary operations
            HirExpression::Unary(un) => self.eval_unary(un),

            // Function calls
            HirExpression::Call(call) => {
                let fn_name = &call.function;

                // Check built-in functions first
                if let Some(&builtin) = self.builtin_fns.get(fn_name) {
                    // Evaluate arguments
                    let args: Result<Vec<_>, _> =
                        call.args.iter().map(|arg| self.eval(arg)).collect();
                    let args = args?;
                    builtin(&args)
                } else if let Some(user_fn) = self.user_fns.get(fn_name).cloned() {
                    // User-defined const function
                    if !user_fn.is_const {
                        return Err(EvalError::NonConstFunction(fn_name.clone()));
                    }

                    // Check argument count
                    if call.args.len() != user_fn.params.len() {
                        return Err(EvalError::InvalidArgCount {
                            expected: user_fn.params.len(),
                            got: call.args.len(),
                        });
                    }

                    // Evaluate user-defined function
                    self.eval_user_function(&user_fn, &call.args)
                } else {
                    Err(EvalError::FunctionNotFound(fn_name.clone()))
                }
            }

            // Field access (e.g., F.total_bits)
            HirExpression::FieldAccess { base, field } => {
                let base_val = self.eval(base)?;
                match base_val {
                    ConstValue::FloatFormat(ref fmt) => match field.as_str() {
                        "total_bits" => Ok(ConstValue::Nat(fmt.total_bits)),
                        "exponent_bits" => Ok(ConstValue::Nat(fmt.exponent_bits)),
                        "mantissa_bits" => Ok(ConstValue::Nat(fmt.mantissa_bits)),
                        "bias" => Ok(ConstValue::Int(fmt.bias)),
                        "name" => Ok(ConstValue::String(fmt.name.clone())),
                        _ => Err(EvalError::FieldNotFound(field.clone())),
                    },
                    ConstValue::Struct(fields) => fields
                        .get(field)
                        .cloned()
                        .ok_or_else(|| EvalError::FieldNotFound(field.clone())),
                    _ => Err(EvalError::TypeMismatch(format!(
                        "Cannot access field '{}' on {:?}",
                        field, base_val
                    ))),
                }
            }

            // If expression (must be const-evaluable)
            HirExpression::If(if_expr) => {
                let cond = self.eval(&if_expr.condition)?;
                match cond {
                    ConstValue::Bool(true) => self.eval(&if_expr.then_expr),
                    ConstValue::Bool(false) => self.eval(&if_expr.else_expr),
                    _ => Err(EvalError::TypeMismatch(
                        "if condition must be boolean".to_string(),
                    )),
                }
            }

            // Cast expressions - evaluate inner expression and convert to target type
            HirExpression::Cast(cast_expr) => {
                let inner_val = self.eval(&cast_expr.expr)?;
                self.eval_cast(inner_val, &cast_expr.target_type)
            }

            // Enum variant - look up the variant value from enum definition
            HirExpression::EnumVariant { enum_type, variant } => {
                // Look up enum definition and extract the value expression (clone to avoid borrow issues)
                let value_info = self.enums.get(enum_type).and_then(|enum_def| {
                    for (idx, v) in enum_def.variants.iter().enumerate() {
                        if v.name == *variant {
                            // Return either the explicit value expression or the implicit index
                            return Some((v.value.clone(), idx));
                        }
                    }
                    None
                });

                match value_info {
                    Some((Some(value_expr), _)) => {
                        // Evaluate the explicit value expression
                        self.eval(&value_expr)
                    }
                    Some((None, idx)) => {
                        // Use implicit index as value
                        Ok(ConstValue::Nat(idx))
                    }
                    None => {
                        // Check if enum type exists
                        if self.enums.contains_key(enum_type) {
                            Err(EvalError::UndefinedSymbol(format!(
                                "Enum variant '{}' not found in '{}'",
                                variant, enum_type
                            )))
                        } else {
                            Err(EvalError::UndefinedSymbol(format!(
                                "Enum type '{}' not found",
                                enum_type
                            )))
                        }
                    }
                }
            }

            // Struct literal evaluation
            // Special handling for FloatFormatImpl -> convert to FloatFormat
            HirExpression::StructLiteral(struct_lit) => {
                // Evaluate all field values
                let mut fields = IndexMap::new();
                for field_init in &struct_lit.fields {
                    let value = self.eval(&field_init.value)?;
                    fields.insert(field_init.name.clone(), value);
                }

                // Special case: Convert FloatFormatImpl to FloatFormat for IEEE 754 formats
                if struct_lit.type_name == "FloatFormatImpl" {
                    // Extract the field values
                    let total_bits = fields
                        .get("total_bits")
                        .and_then(|v| v.as_nat())
                        .unwrap_or(0);
                    let exponent_bits = fields
                        .get("exponent_bits")
                        .and_then(|v| v.as_nat())
                        .unwrap_or(0);
                    let mantissa_bits = fields
                        .get("mantissa_bits")
                        .and_then(|v| v.as_nat())
                        .unwrap_or(0);
                    let bias = fields.get("bias").and_then(|v| v.as_int()).unwrap_or(0);

                    Ok(ConstValue::FloatFormat(FloatFormatValue {
                        total_bits,
                        exponent_bits,
                        mantissa_bits,
                        bias,
                        name: format!("fp{}", total_bits),
                    }))
                } else {
                    // General struct: return as Struct value
                    Ok(ConstValue::Struct(fields))
                }
            }

            // Other expressions are not constant
            _ => Err(EvalError::NotConstant(format!(
                "Expression {:?} is not constant",
                expr
            ))),
        }
    }

    /// Evaluate a user-defined const function
    fn eval_user_function(
        &mut self,
        func: &HirFunction,
        args: &[HirExpression],
    ) -> Result<ConstValue, EvalError> {
        // Increment recursion depth
        self.recursion_depth += 1;

        // Save current bindings (for restoring later)
        let saved_bindings = self.const_bindings.clone();

        // Bind parameters to argument values
        for (param, arg_expr) in func.params.iter().zip(args.iter()) {
            let arg_val = self.eval(arg_expr)?;
            self.const_bindings.insert(param.name.clone(), arg_val);
        }

        // Evaluate function body
        let result = self.eval_function_body(&func.body);

        // Restore bindings and decrement recursion depth
        self.const_bindings = saved_bindings;
        self.recursion_depth -= 1;

        result
    }

    /// Evaluate function body and extract return value
    fn eval_function_body(&mut self, body: &[HirStatement]) -> Result<ConstValue, EvalError> {
        // Look for a return statement or expression statement
        for stmt in body {
            match stmt {
                HirStatement::Return(Some(expr)) => {
                    return self.eval(expr);
                }
                HirStatement::Return(None) => {
                    return Err(EvalError::TypeMismatch(
                        "Const function must return a value".to_string(),
                    ));
                }
                HirStatement::Expression(expr) => {
                    // Last expression is the return value (Rust-style)
                    return self.eval(expr);
                }
                HirStatement::If(if_stmt) => {
                    // Evaluate if condition
                    let cond = self.eval(&if_stmt.condition)?;
                    match cond {
                        ConstValue::Bool(true) => {
                            return self.eval_function_body(&if_stmt.then_statements);
                        }
                        ConstValue::Bool(false) => {
                            if let Some(ref else_stmts) = if_stmt.else_statements {
                                return self.eval_function_body(else_stmts);
                            }
                        }
                        _ => {
                            return Err(EvalError::TypeMismatch(
                                "If condition must be boolean".to_string(),
                            ));
                        }
                    }
                }
                HirStatement::Let(let_stmt) => {
                    // Evaluate let binding
                    let val = self.eval(&let_stmt.value)?;
                    self.const_bindings.insert(let_stmt.name.clone(), val);
                }
                _ => {
                    // Other statements cannot appear in const functions
                    return Err(EvalError::NotConstant(
                        "Statement not allowed in const function".to_string(),
                    ));
                }
            }
        }

        Err(EvalError::TypeMismatch(
            "Const function must have a return value".to_string(),
        ))
    }

    /// Evaluate a literal
    fn eval_literal(&self, lit: &HirLiteral) -> Result<ConstValue, EvalError> {
        match lit {
            HirLiteral::Integer(n) => Ok(ConstValue::Nat(*n as usize)),
            HirLiteral::Boolean(b) => Ok(ConstValue::Bool(*b)),
            HirLiteral::Float(f) => Ok(ConstValue::Float(*f)),
            HirLiteral::String(s) => Ok(ConstValue::String(s.clone())),
            _ => Err(EvalError::NotConstant("Complex literal".to_string())),
        }
    }

    /// Evaluate binary operation
    fn eval_binary(&mut self, bin: &crate::hir::HirBinaryExpr) -> Result<ConstValue, EvalError> {
        let left = self.eval(&bin.left)?;
        let right = self.eval(&bin.right)?;

        // Coerce mixed Int/Nat operands to a common type (promotes to Int)
        let (left, right) = match (&left, &right) {
            (ConstValue::Int(_), ConstValue::Nat(n)) => (left, ConstValue::Int(*n as i64)),
            (ConstValue::Nat(n), ConstValue::Int(_)) => (ConstValue::Int(*n as i64), right),
            (ConstValue::Float(_), ConstValue::Nat(n)) => (left, ConstValue::Float(*n as f64)),
            (ConstValue::Nat(n), ConstValue::Float(_)) => (ConstValue::Float(*n as f64), right),
            (ConstValue::Float(_), ConstValue::Int(n)) => (left, ConstValue::Float(*n as f64)),
            (ConstValue::Int(n), ConstValue::Float(_)) => (ConstValue::Float(*n as f64), right),
            _ => (left, right),
        };

        match bin.op {
            HirBinaryOp::Add | HirBinaryOp::WidenAdd => match (left, right) {
                (ConstValue::Nat(a), ConstValue::Nat(b)) => a
                    .checked_add(b)
                    .map(ConstValue::Nat)
                    .ok_or_else(|| EvalError::Overflow("Nat addition overflow".to_string())),
                (ConstValue::Int(a), ConstValue::Int(b)) => a
                    .checked_add(b)
                    .map(ConstValue::Int)
                    .ok_or_else(|| EvalError::Overflow("Int addition overflow".to_string())),
                (ConstValue::Float(a), ConstValue::Float(b)) => Ok(ConstValue::Float(a + b)),
                _ => Err(EvalError::TypeMismatch(
                    "Cannot add these types".to_string(),
                )),
            },

            HirBinaryOp::Sub => match (left, right) {
                (ConstValue::Nat(a), ConstValue::Nat(b)) if a >= b => Ok(ConstValue::Nat(a - b)),
                (ConstValue::Nat(a), ConstValue::Nat(b)) => {
                    Ok(ConstValue::Int(a as i64 - b as i64))
                }
                (ConstValue::Int(a), ConstValue::Int(b)) => Ok(ConstValue::Int(a - b)),
                (ConstValue::Float(a), ConstValue::Float(b)) => Ok(ConstValue::Float(a - b)),
                _ => Err(EvalError::TypeMismatch(
                    "Cannot subtract these types".to_string(),
                )),
            },

            HirBinaryOp::Mul => match (left, right) {
                (ConstValue::Nat(a), ConstValue::Nat(b)) => a
                    .checked_mul(b)
                    .map(ConstValue::Nat)
                    .ok_or_else(|| EvalError::Overflow("Nat multiplication overflow".to_string())),
                (ConstValue::Int(a), ConstValue::Int(b)) => a
                    .checked_mul(b)
                    .map(ConstValue::Int)
                    .ok_or_else(|| EvalError::Overflow("Int multiplication overflow".to_string())),
                (ConstValue::Float(a), ConstValue::Float(b)) => Ok(ConstValue::Float(a * b)),
                _ => Err(EvalError::TypeMismatch(
                    "Cannot multiply these types".to_string(),
                )),
            },

            HirBinaryOp::Div => match (left, right) {
                (ConstValue::Nat(a), ConstValue::Nat(b)) if b != 0 => Ok(ConstValue::Nat(a / b)),
                (ConstValue::Int(a), ConstValue::Int(b)) if b != 0 => Ok(ConstValue::Int(a / b)),
                (ConstValue::Float(a), ConstValue::Float(b)) => Ok(ConstValue::Float(a / b)),
                (_, ConstValue::Nat(0)) | (_, ConstValue::Int(0)) => Err(EvalError::DivisionByZero),
                _ => Err(EvalError::TypeMismatch(
                    "Cannot divide these types".to_string(),
                )),
            },

            HirBinaryOp::Mod => match (left, right) {
                (ConstValue::Nat(a), ConstValue::Nat(b)) if b != 0 => Ok(ConstValue::Nat(a % b)),
                (ConstValue::Int(a), ConstValue::Int(b)) if b != 0 => Ok(ConstValue::Int(a % b)),
                (_, ConstValue::Nat(0)) | (_, ConstValue::Int(0)) => Err(EvalError::DivisionByZero),
                _ => Err(EvalError::TypeMismatch(
                    "Cannot modulo these types".to_string(),
                )),
            },

            HirBinaryOp::Equal => Ok(ConstValue::Bool(left == right)),
            HirBinaryOp::NotEqual => Ok(ConstValue::Bool(left != right)),

            HirBinaryOp::Less => match (left, right) {
                (ConstValue::Nat(a), ConstValue::Nat(b)) => Ok(ConstValue::Bool(a < b)),
                (ConstValue::Int(a), ConstValue::Int(b)) => Ok(ConstValue::Bool(a < b)),
                (ConstValue::Float(a), ConstValue::Float(b)) => Ok(ConstValue::Bool(a < b)),
                _ => Err(EvalError::TypeMismatch(
                    "Cannot compare these types".to_string(),
                )),
            },

            HirBinaryOp::LessEqual => match (left, right) {
                (ConstValue::Nat(a), ConstValue::Nat(b)) => Ok(ConstValue::Bool(a <= b)),
                (ConstValue::Int(a), ConstValue::Int(b)) => Ok(ConstValue::Bool(a <= b)),
                (ConstValue::Float(a), ConstValue::Float(b)) => Ok(ConstValue::Bool(a <= b)),
                _ => Err(EvalError::TypeMismatch(
                    "Cannot compare these types".to_string(),
                )),
            },

            HirBinaryOp::Greater => match (left, right) {
                (ConstValue::Nat(a), ConstValue::Nat(b)) => Ok(ConstValue::Bool(a > b)),
                (ConstValue::Int(a), ConstValue::Int(b)) => Ok(ConstValue::Bool(a > b)),
                (ConstValue::Float(a), ConstValue::Float(b)) => Ok(ConstValue::Bool(a > b)),
                _ => Err(EvalError::TypeMismatch(
                    "Cannot compare these types".to_string(),
                )),
            },

            HirBinaryOp::GreaterEqual => match (left, right) {
                (ConstValue::Nat(a), ConstValue::Nat(b)) => Ok(ConstValue::Bool(a >= b)),
                (ConstValue::Int(a), ConstValue::Int(b)) => Ok(ConstValue::Bool(a >= b)),
                (ConstValue::Float(a), ConstValue::Float(b)) => Ok(ConstValue::Bool(a >= b)),
                _ => Err(EvalError::TypeMismatch(
                    "Cannot compare these types".to_string(),
                )),
            },

            HirBinaryOp::LogicalAnd => match (left, right) {
                (ConstValue::Bool(a), ConstValue::Bool(b)) => Ok(ConstValue::Bool(a && b)),
                _ => Err(EvalError::TypeMismatch(
                    "Logical AND requires booleans".to_string(),
                )),
            },

            HirBinaryOp::LogicalOr => match (left, right) {
                (ConstValue::Bool(a), ConstValue::Bool(b)) => Ok(ConstValue::Bool(a || b)),
                _ => Err(EvalError::TypeMismatch(
                    "Logical OR requires booleans".to_string(),
                )),
            },

            HirBinaryOp::LeftShift => match (left, right) {
                (ConstValue::Nat(a), ConstValue::Nat(b)) => {
                    if b >= usize::BITS as usize {
                        Ok(ConstValue::Nat(0)) // Shift beyond width yields 0
                    } else {
                        a.checked_shl(b as u32).map(ConstValue::Nat).ok_or_else(|| {
                            EvalError::Overflow("Nat left shift overflow".to_string())
                        })
                    }
                }
                (ConstValue::Int(a), ConstValue::Nat(b)) => {
                    if b >= 64 {
                        Ok(ConstValue::Int(0)) // Shift beyond width yields 0
                    } else {
                        a.checked_shl(b as u32).map(ConstValue::Int).ok_or_else(|| {
                            EvalError::Overflow("Int left shift overflow".to_string())
                        })
                    }
                }
                _ => Err(EvalError::TypeMismatch(
                    "Cannot shift these types".to_string(),
                )),
            },

            HirBinaryOp::RightShift => match (left, right) {
                (ConstValue::Nat(a), ConstValue::Nat(b)) => {
                    if b >= usize::BITS as usize {
                        Ok(ConstValue::Nat(0)) // Shift beyond width yields 0
                    } else {
                        Ok(ConstValue::Nat(a >> b))
                    }
                }
                (ConstValue::Int(a), ConstValue::Nat(b)) => {
                    if b >= 64 {
                        // For signed right shift, propagate sign bit
                        Ok(ConstValue::Int(if a < 0 { -1 } else { 0 }))
                    } else {
                        Ok(ConstValue::Int(a >> b))
                    }
                }
                _ => Err(EvalError::TypeMismatch(
                    "Cannot shift these types".to_string(),
                )),
            },

            HirBinaryOp::And => match (left, right) {
                (ConstValue::Nat(a), ConstValue::Nat(b)) => Ok(ConstValue::Nat(a & b)),
                (ConstValue::Int(a), ConstValue::Int(b)) => Ok(ConstValue::Int(a & b)),
                _ => Err(EvalError::TypeMismatch(
                    "Bitwise AND requires integers".to_string(),
                )),
            },

            HirBinaryOp::Or => match (left, right) {
                (ConstValue::Nat(a), ConstValue::Nat(b)) => Ok(ConstValue::Nat(a | b)),
                (ConstValue::Int(a), ConstValue::Int(b)) => Ok(ConstValue::Int(a | b)),
                _ => Err(EvalError::TypeMismatch(
                    "Bitwise OR requires integers".to_string(),
                )),
            },

            HirBinaryOp::Xor => match (left, right) {
                (ConstValue::Nat(a), ConstValue::Nat(b)) => Ok(ConstValue::Nat(a ^ b)),
                (ConstValue::Int(a), ConstValue::Int(b)) => Ok(ConstValue::Int(a ^ b)),
                _ => Err(EvalError::TypeMismatch(
                    "Bitwise XOR requires integers".to_string(),
                )),
            },
        }
    }

    /// Evaluate unary operation
    fn eval_unary(&mut self, un: &crate::hir::HirUnaryExpr) -> Result<ConstValue, EvalError> {
        let operand = self.eval(&un.operand)?;

        match un.op {
            HirUnaryOp::Negate => match operand {
                ConstValue::Int(n) => Ok(ConstValue::Int(-n)),
                ConstValue::Nat(n) => Ok(ConstValue::Int(-(n as i64))),
                ConstValue::Float(f) => Ok(ConstValue::Float(-f)),
                _ => Err(EvalError::TypeMismatch(
                    "Cannot negate this type".to_string(),
                )),
            },

            HirUnaryOp::Not => match operand {
                ConstValue::Bool(b) => Ok(ConstValue::Bool(!b)),
                _ => Err(EvalError::TypeMismatch(
                    "Logical NOT requires boolean".to_string(),
                )),
            },

            HirUnaryOp::BitwiseNot => match operand {
                ConstValue::Nat(n) => Ok(ConstValue::Nat(!n)),
                ConstValue::Int(n) => Ok(ConstValue::Int(!n)),
                _ => Err(EvalError::TypeMismatch(
                    "Bitwise NOT requires integer".to_string(),
                )),
            },

            // Reduction operators cannot be evaluated at compile time
            // They require runtime array values
            HirUnaryOp::AndReduce | HirUnaryOp::OrReduce | HirUnaryOp::XorReduce => {
                Err(EvalError::NotConstant(
                    "Reduction operators cannot be evaluated at compile time".to_string(),
                ))
            }
        }
    }

    /// Evaluate a cast expression
    /// Handles type conversions including float-to-bits (IEEE 754)
    fn eval_cast(&self, value: ConstValue, target_type: &HirType) -> Result<ConstValue, EvalError> {
        match (value, target_type) {
            // Float to bit[32]: Convert to IEEE 754 single-precision bit pattern
            (ConstValue::Float(f), HirType::Bit(32)) => {
                let f32_val = f as f32;
                let bits = f32_val.to_bits();
                Ok(ConstValue::Nat(bits as usize))
            }

            // Float to bit[64]: Convert to IEEE 754 double-precision bit pattern
            (ConstValue::Float(f), HirType::Bit(64)) => {
                let bits = f.to_bits();
                // Store as Int since it might not fit in usize on 32-bit platforms
                Ok(ConstValue::Int(bits as i64))
            }

            // Float to Float32/Float64: Type annotation, preserve value
            (ConstValue::Float(f), HirType::Float32) => Ok(ConstValue::Float(f)),
            (ConstValue::Float(f), HirType::Float64) => Ok(ConstValue::Float(f)),

            // Integer to float type: Convert to float
            (ConstValue::Nat(n), HirType::Float32 | HirType::Float64) => {
                Ok(ConstValue::Float(n as f64))
            }
            (ConstValue::Int(n), HirType::Float32 | HirType::Float64) => {
                Ok(ConstValue::Float(n as f64))
            }

            // Integer to bit[N]: Preserve value (truncate/extend as needed)
            (ConstValue::Nat(n), HirType::Bit(width)) => {
                let mask = if *width >= 64 {
                    u64::MAX
                } else {
                    (1u64 << width) - 1
                };
                Ok(ConstValue::Nat((n as u64 & mask) as usize))
            }
            (ConstValue::Int(n), HirType::Bit(width)) => {
                let mask = if *width >= 64 {
                    u64::MAX
                } else {
                    (1u64 << width) - 1
                };
                Ok(ConstValue::Nat((n as u64 & mask) as usize))
            }

            // Integer type conversions
            (ConstValue::Nat(n), HirType::Int(_)) => Ok(ConstValue::Int(n as i64)),
            (ConstValue::Int(n), HirType::Nat(_)) => {
                if n >= 0 {
                    Ok(ConstValue::Nat(n as usize))
                } else {
                    Err(EvalError::TypeMismatch(format!(
                        "Cannot cast negative value {} to unsigned type",
                        n
                    )))
                }
            }

            // Same-type casts (identity)
            (v @ ConstValue::Nat(_), HirType::Nat(_)) => Ok(v),
            (v @ ConstValue::Int(_), HirType::Int(_)) => Ok(v),
            (v @ ConstValue::Bool(_), HirType::Bool) => Ok(v),

            // Unsupported cast
            (val, ty) => Err(EvalError::TypeMismatch(format!(
                "Cannot cast {:?} to {:?}",
                val, ty
            ))),
        }
    }
}

// ============================================================================
// Built-in Const Functions
// ============================================================================

/// Ceiling log base 2
fn builtin_clog2(args: &[ConstValue]) -> Result<ConstValue, EvalError> {
    if args.len() != 1 {
        return Err(EvalError::InvalidArgCount {
            expected: 1,
            got: args.len(),
        });
    }

    let n = args[0].as_nat().ok_or_else(|| {
        EvalError::TypeMismatch("clog2 requires natural number argument".to_string())
    })?;

    let result = if n <= 1 {
        0
    } else {
        (n - 1).ilog2() as usize + 1
    };

    Ok(ConstValue::Nat(result))
}

/// Check if power of 2
fn builtin_is_power_of_2(args: &[ConstValue]) -> Result<ConstValue, EvalError> {
    if args.len() != 1 {
        return Err(EvalError::InvalidArgCount {
            expected: 1,
            got: args.len(),
        });
    }

    let n = args[0].as_nat().ok_or_else(|| {
        EvalError::TypeMismatch("is_power_of_2 requires natural number argument".to_string())
    })?;

    let result = n > 0 && (n & (n - 1)) == 0;
    Ok(ConstValue::Bool(result))
}

/// Maximum of two numbers
fn builtin_max(args: &[ConstValue]) -> Result<ConstValue, EvalError> {
    if args.len() != 2 {
        return Err(EvalError::InvalidArgCount {
            expected: 2,
            got: args.len(),
        });
    }

    match (&args[0], &args[1]) {
        (ConstValue::Nat(a), ConstValue::Nat(b)) => Ok(ConstValue::Nat(*a.max(b))),
        (ConstValue::Int(a), ConstValue::Int(b)) => Ok(ConstValue::Int(*a.max(b))),
        (ConstValue::Float(a), ConstValue::Float(b)) => Ok(ConstValue::Float(a.max(*b))),
        _ => Err(EvalError::TypeMismatch(
            "max requires matching numeric types".to_string(),
        )),
    }
}

/// Minimum of two numbers
fn builtin_min(args: &[ConstValue]) -> Result<ConstValue, EvalError> {
    if args.len() != 2 {
        return Err(EvalError::InvalidArgCount {
            expected: 2,
            got: args.len(),
        });
    }

    match (&args[0], &args[1]) {
        (ConstValue::Nat(a), ConstValue::Nat(b)) => Ok(ConstValue::Nat(*a.min(b))),
        (ConstValue::Int(a), ConstValue::Int(b)) => Ok(ConstValue::Int(*a.min(b))),
        (ConstValue::Float(a), ConstValue::Float(b)) => Ok(ConstValue::Float(a.min(*b))),
        _ => Err(EvalError::TypeMismatch(
            "min requires matching numeric types".to_string(),
        )),
    }
}

/// Absolute value
fn builtin_abs(args: &[ConstValue]) -> Result<ConstValue, EvalError> {
    if args.len() != 1 {
        return Err(EvalError::InvalidArgCount {
            expected: 1,
            got: args.len(),
        });
    }

    match &args[0] {
        ConstValue::Int(n) => Ok(ConstValue::Int(n.abs())),
        ConstValue::Nat(n) => Ok(ConstValue::Nat(*n)),
        ConstValue::Float(f) => Ok(ConstValue::Float(f.abs())),
        _ => Err(EvalError::TypeMismatch(
            "abs requires numeric argument".to_string(),
        )),
    }
}

/// Power of 2: compute 2^x
fn builtin_pow2(args: &[ConstValue]) -> Result<ConstValue, EvalError> {
    if args.len() != 1 {
        return Err(EvalError::InvalidArgCount {
            expected: 1,
            got: args.len(),
        });
    }

    let exp = args[0].as_nat().ok_or_else(|| {
        EvalError::TypeMismatch("pow2 requires natural number argument".to_string())
    })?;

    if exp >= usize::BITS as usize {
        return Err(EvalError::TypeMismatch(format!(
            "pow2 exponent {} is too large (max {})",
            exp,
            usize::BITS - 1
        )));
    }

    Ok(ConstValue::Nat(1usize << exp))
}

/// General power: compute base^exp
fn builtin_pow(args: &[ConstValue]) -> Result<ConstValue, EvalError> {
    if args.len() != 2 {
        return Err(EvalError::InvalidArgCount {
            expected: 2,
            got: args.len(),
        });
    }

    let base = args[0]
        .as_nat()
        .ok_or_else(|| EvalError::TypeMismatch("pow requires natural number base".to_string()))?;

    let exp = args[1].as_nat().ok_or_else(|| {
        EvalError::TypeMismatch("pow requires natural number exponent".to_string())
    })?;

    // Use checked_pow to detect overflow
    match base.checked_pow(exp as u32) {
        Some(result) => Ok(ConstValue::Nat(result)),
        None => Err(EvalError::TypeMismatch(format!(
            "pow overflow: {}^{}",
            base, exp
        ))),
    }
}

/// Population count: count number of 1 bits
fn builtin_popcount(args: &[ConstValue]) -> Result<ConstValue, EvalError> {
    if args.len() != 1 {
        return Err(EvalError::InvalidArgCount {
            expected: 1,
            got: args.len(),
        });
    }

    let n = args[0].as_nat().ok_or_else(|| {
        EvalError::TypeMismatch("popcount requires natural number argument".to_string())
    })?;

    Ok(ConstValue::Nat(n.count_ones() as usize))
}

/// Count leading zeros
fn builtin_clz(args: &[ConstValue]) -> Result<ConstValue, EvalError> {
    if args.len() != 2 {
        return Err(EvalError::InvalidArgCount {
            expected: 2,
            got: args.len(),
        });
    }

    let n = args[0].as_nat().ok_or_else(|| {
        EvalError::TypeMismatch("clz requires natural number argument".to_string())
    })?;

    let width = args[1]
        .as_nat()
        .ok_or_else(|| EvalError::TypeMismatch("clz requires width argument".to_string()))?;

    if width > usize::BITS as usize {
        return Err(EvalError::TypeMismatch(format!(
            "clz width {} exceeds maximum {}",
            width,
            usize::BITS
        )));
    }

    // Count leading zeros within the specified width
    let leading_zeros = if n == 0 {
        width
    } else {
        let total_clz = n.leading_zeros() as usize;
        let bits_used = usize::BITS as usize;
        if total_clz >= bits_used - width {
            width - (bits_used - total_clz)
        } else {
            0
        }
    };

    Ok(ConstValue::Nat(leading_zeros))
}

/// Count trailing zeros
fn builtin_ctz(args: &[ConstValue]) -> Result<ConstValue, EvalError> {
    if args.len() != 1 {
        return Err(EvalError::InvalidArgCount {
            expected: 1,
            got: args.len(),
        });
    }

    let n = args[0].as_nat().ok_or_else(|| {
        EvalError::TypeMismatch("ctz requires natural number argument".to_string())
    })?;

    let trailing_zeros = if n == 0 {
        usize::BITS as usize
    } else {
        n.trailing_zeros() as usize
    };

    Ok(ConstValue::Nat(trailing_zeros))
}

/// Reverse bits within a specified width
fn builtin_reverse_bits(args: &[ConstValue]) -> Result<ConstValue, EvalError> {
    if args.len() != 2 {
        return Err(EvalError::InvalidArgCount {
            expected: 2,
            got: args.len(),
        });
    }

    let n = args[0].as_nat().ok_or_else(|| {
        EvalError::TypeMismatch("reverse_bits requires natural number argument".to_string())
    })?;

    let width = args[1].as_nat().ok_or_else(|| {
        EvalError::TypeMismatch("reverse_bits requires width argument".to_string())
    })?;

    if width > usize::BITS as usize {
        return Err(EvalError::TypeMismatch(format!(
            "reverse_bits width {} exceeds maximum {}",
            width,
            usize::BITS
        )));
    }

    // Reverse bits algorithmically
    let mut result = 0usize;
    let mut temp = n;
    for _ in 0..width {
        result = (result << 1) | (temp & 1);
        temp >>= 1;
    }

    Ok(ConstValue::Nat(result))
}

/// Greatest common divisor (Euclidean algorithm)
fn builtin_gcd(args: &[ConstValue]) -> Result<ConstValue, EvalError> {
    if args.len() != 2 {
        return Err(EvalError::InvalidArgCount {
            expected: 2,
            got: args.len(),
        });
    }

    let mut a = args[0].as_nat().ok_or_else(|| {
        EvalError::TypeMismatch("gcd requires natural number arguments".to_string())
    })?;

    let mut b = args[1].as_nat().ok_or_else(|| {
        EvalError::TypeMismatch("gcd requires natural number arguments".to_string())
    })?;

    // Euclidean algorithm
    while b != 0 {
        let temp = b;
        b = a % b;
        a = temp;
    }

    Ok(ConstValue::Nat(a))
}

/// Least common multiple
fn builtin_lcm(args: &[ConstValue]) -> Result<ConstValue, EvalError> {
    if args.len() != 2 {
        return Err(EvalError::InvalidArgCount {
            expected: 2,
            got: args.len(),
        });
    }

    let a = args[0].as_nat().ok_or_else(|| {
        EvalError::TypeMismatch("lcm requires natural number arguments".to_string())
    })?;

    let b = args[1].as_nat().ok_or_else(|| {
        EvalError::TypeMismatch("lcm requires natural number arguments".to_string())
    })?;

    if a == 0 || b == 0 {
        return Ok(ConstValue::Nat(0));
    }

    // LCM = (a * b) / GCD(a, b)
    // Compute GCD inline to avoid recursion
    let mut gcd_a = a;
    let mut gcd_b = b;
    while gcd_b != 0 {
        let temp = gcd_b;
        gcd_b = gcd_a % gcd_b;
        gcd_a = temp;
    }
    let gcd = gcd_a;

    // Use checked arithmetic to detect overflow
    match (a / gcd).checked_mul(b) {
        Some(result) => Ok(ConstValue::Nat(result)),
        None => Err(EvalError::TypeMismatch(format!(
            "lcm overflow: lcm({}, {})",
            a, b
        ))),
    }
}

/// Gray code encoding
fn builtin_gray_encode(args: &[ConstValue]) -> Result<ConstValue, EvalError> {
    if args.len() != 1 {
        return Err(EvalError::InvalidArgCount {
            expected: 1,
            got: args.len(),
        });
    }

    let n = args[0].as_nat().ok_or_else(|| {
        EvalError::TypeMismatch("gray_encode requires natural number argument".to_string())
    })?;

    // Gray code: G = B XOR (B >> 1)
    Ok(ConstValue::Nat(n ^ (n >> 1)))
}

/// Gray code decoding
fn builtin_gray_decode(args: &[ConstValue]) -> Result<ConstValue, EvalError> {
    if args.len() != 1 {
        return Err(EvalError::InvalidArgCount {
            expected: 1,
            got: args.len(),
        });
    }

    let gray = args[0].as_nat().ok_or_else(|| {
        EvalError::TypeMismatch("gray_decode requires natural number argument".to_string())
    })?;

    // Decode gray code by XORing with itself shifted right repeatedly
    let mut binary = gray;
    let mut shift = 1;
    while shift < usize::BITS as usize {
        binary ^= gray >> shift;
        shift <<= 1;
    }

    Ok(ConstValue::Nat(binary))
}

// ============================================================================
// VHDL Math Built-in Functions (IEEE.MATH_REAL compatible)
// ============================================================================

/// Log base 2: Nat/Int/Float → Float
fn builtin_log2(args: &[ConstValue]) -> Result<ConstValue, EvalError> {
    if args.len() != 1 {
        return Err(EvalError::InvalidArgCount {
            expected: 1,
            got: args.len(),
        });
    }

    let x = match &args[0] {
        ConstValue::Nat(n) => *n as f64,
        ConstValue::Int(n) => *n as f64,
        ConstValue::Float(f) => *f,
        _ => {
            return Err(EvalError::TypeMismatch(
                "log2 requires numeric argument".to_string(),
            ))
        }
    };

    if x <= 0.0 {
        return Err(EvalError::TypeMismatch(
            "log2 argument must be positive".to_string(),
        ));
    }

    Ok(ConstValue::Float(x.log2()))
}

/// Ceiling: Float → Nat
fn builtin_ceil(args: &[ConstValue]) -> Result<ConstValue, EvalError> {
    if args.len() != 1 {
        return Err(EvalError::InvalidArgCount {
            expected: 1,
            got: args.len(),
        });
    }

    match &args[0] {
        ConstValue::Float(f) => Ok(ConstValue::Nat(f.ceil() as usize)),
        ConstValue::Nat(n) => Ok(ConstValue::Nat(*n)),
        ConstValue::Int(n) => Ok(ConstValue::Nat(*n as usize)),
        _ => Err(EvalError::TypeMismatch(
            "ceil requires numeric argument".to_string(),
        )),
    }
}

/// Floor: Float → Nat
fn builtin_floor(args: &[ConstValue]) -> Result<ConstValue, EvalError> {
    if args.len() != 1 {
        return Err(EvalError::InvalidArgCount {
            expected: 1,
            got: args.len(),
        });
    }

    match &args[0] {
        ConstValue::Float(f) => Ok(ConstValue::Nat(f.floor() as usize)),
        ConstValue::Nat(n) => Ok(ConstValue::Nat(*n)),
        ConstValue::Int(n) => Ok(ConstValue::Nat(*n as usize)),
        _ => Err(EvalError::TypeMismatch(
            "floor requires numeric argument".to_string(),
        )),
    }
}

/// Real: Nat/Int → Float (VHDL type conversion)
fn builtin_real(args: &[ConstValue]) -> Result<ConstValue, EvalError> {
    if args.len() != 1 {
        return Err(EvalError::InvalidArgCount {
            expected: 1,
            got: args.len(),
        });
    }

    match &args[0] {
        ConstValue::Nat(n) => Ok(ConstValue::Float(*n as f64)),
        ConstValue::Int(n) => Ok(ConstValue::Float(*n as f64)),
        ConstValue::Float(f) => Ok(ConstValue::Float(*f)),
        _ => Err(EvalError::TypeMismatch(
            "real requires numeric argument".to_string(),
        )),
    }
}

/// Integer: Float → Int (truncate toward zero, VHDL semantics)
fn builtin_integer(args: &[ConstValue]) -> Result<ConstValue, EvalError> {
    if args.len() != 1 {
        return Err(EvalError::InvalidArgCount {
            expected: 1,
            got: args.len(),
        });
    }

    match &args[0] {
        ConstValue::Float(f) => Ok(ConstValue::Int(*f as i64)),
        ConstValue::Nat(n) => Ok(ConstValue::Int(*n as i64)),
        ConstValue::Int(n) => Ok(ConstValue::Int(*n)),
        _ => Err(EvalError::TypeMismatch(
            "integer requires numeric argument".to_string(),
        )),
    }
}

impl Default for ConstEvaluator {
    fn default() -> Self {
        Self::new()
    }
}

/// The name suffix a const generic argument contributes to a specialized
/// entity name — `FpAdd` + `IEEE754_32` becomes `FpAdd_fp32`.
///
/// Two places construct these names: the instantiation site here, and
/// `apply_pending_specializations` in compiler.rs when it redirects a
/// specialized implementation's child instances. They must agree exactly —
/// the specialized entity is looked up by name — so they share one function
/// rather than two copies that can drift.
pub fn specialized_name_suffix(value: &ConstValue) -> String {
    match value {
        ConstValue::Nat(n) => n.to_string(),
        ConstValue::Int(i) => {
            if *i >= 0 {
                i.to_string()
            } else {
                format!("n{}", i.abs())
            }
        }
        ConstValue::Bool(b) => if *b { "true" } else { "false" }.to_string(),
        ConstValue::String(s) => s.replace([' ', '-'], "_"),
        ConstValue::Float(f) => format!("f{}", f.to_bits()),
        ConstValue::FloatFormat(fmt) => format!("fp{}", fmt.total_bits),
        ConstValue::Struct(_) => "struct".to_string(),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::hir::{HirBinaryExpr, HirBinaryOp, HirExpression, HirLiteral, ImplStyle};

    #[test]
    fn test_eval_literal() {
        let mut eval = ConstEvaluator::new();

        let expr = HirExpression::Literal(HirLiteral::Integer(42));
        assert_eq!(eval.eval(&expr).unwrap(), ConstValue::Nat(42));

        let expr = HirExpression::Literal(HirLiteral::Boolean(true));
        assert_eq!(eval.eval(&expr).unwrap(), ConstValue::Bool(true));
    }

    #[test]
    fn test_eval_arithmetic() {
        let mut eval = ConstEvaluator::new();

        // 2 + 3
        let expr = HirExpression::Binary(HirBinaryExpr {
            op: HirBinaryOp::Add,
            left: Box::new(HirExpression::Literal(HirLiteral::Integer(2))),
            right: Box::new(HirExpression::Literal(HirLiteral::Integer(3))),
            is_trait_op: false,
            impl_style: ImplStyle::default(),
        });
        assert_eq!(eval.eval(&expr).unwrap(), ConstValue::Nat(5));

        // 10 * 5
        let expr = HirExpression::Binary(HirBinaryExpr {
            op: HirBinaryOp::Mul,
            left: Box::new(HirExpression::Literal(HirLiteral::Integer(10))),
            right: Box::new(HirExpression::Literal(HirLiteral::Integer(5))),
            is_trait_op: false,
            impl_style: ImplStyle::default(),
        });
        assert_eq!(eval.eval(&expr).unwrap(), ConstValue::Nat(50));
    }

    #[test]
    fn test_clog2() {
        let mut eval = ConstEvaluator::new();

        // clog2(1024) = 10
        let expr = HirExpression::Call(crate::hir::HirCallExpr {
            function: "clog2".to_string(),
            type_args: vec![],
            named_type_args: IndexMap::new(),
            args: vec![HirExpression::Literal(HirLiteral::Integer(1024))],
            impl_style: crate::hir::ImplStyle::default(),
        });
        assert_eq!(eval.eval(&expr).unwrap(), ConstValue::Nat(10));

        // clog2(1) = 0
        let expr = HirExpression::Call(crate::hir::HirCallExpr {
            function: "clog2".to_string(),
            type_args: vec![],
            named_type_args: IndexMap::new(),
            args: vec![HirExpression::Literal(HirLiteral::Integer(1))],
            impl_style: crate::hir::ImplStyle::default(),
        });
        assert_eq!(eval.eval(&expr).unwrap(), ConstValue::Nat(0));
    }

    #[test]
    fn test_generic_param() {
        let mut eval = ConstEvaluator::new();
        eval.bind("N".to_string(), ConstValue::Nat(8));

        // N + 1 = 9
        let expr = HirExpression::Binary(HirBinaryExpr {
            op: HirBinaryOp::Add,
            left: Box::new(HirExpression::GenericParam("N".to_string())),
            right: Box::new(HirExpression::Literal(HirLiteral::Integer(1))),
            is_trait_op: false,
            impl_style: ImplStyle::default(),
        });
        assert_eq!(eval.eval(&expr).unwrap(), ConstValue::Nat(9));
    }

    #[test]
    fn test_field_access() {
        let mut eval = ConstEvaluator::new();

        // Create FloatFormat value
        let ieee754_32 = ConstValue::FloatFormat(FloatFormatValue {
            total_bits: 32,
            exponent_bits: 8,
            mantissa_bits: 23,
            bias: 127,
            name: "IEEE754-single".to_string(),
        });

        eval.bind("F".to_string(), ieee754_32);

        // F.total_bits = 32
        let expr = HirExpression::FieldAccess {
            base: Box::new(HirExpression::GenericParam("F".to_string())),
            field: "total_bits".to_string(),
        };
        assert_eq!(eval.eval(&expr).unwrap(), ConstValue::Nat(32));
    }

    #[test]
    fn test_named_constant_resolution() {
        // Test that named constants registered via register_constants can be
        // resolved when referenced as GenericParam
        let mut eval = ConstEvaluator::new();

        // Simulate: const WIDTH: nat = 32;
        let width_const = crate::hir::HirConstant {
            id: crate::hir::ConstantId(1),
            name: "WIDTH".to_string(),
            const_type: HirType::Nat(0),
            value: HirExpression::Literal(HirLiteral::Integer(32)),
            comments: vec![],
        };

        eval.register_constants(&[width_const]);

        // GenericParam("WIDTH") should resolve to 32
        let expr = HirExpression::GenericParam("WIDTH".to_string());
        assert_eq!(eval.eval(&expr).unwrap(), ConstValue::Nat(32));
    }

    #[test]
    fn test_named_constant_in_expression() {
        // Test that named constants can be used in expressions
        // e.g., DEPTH * 2 where DEPTH is a const
        let mut eval = ConstEvaluator::new();

        // const DEPTH: nat = 16;
        let depth_const = crate::hir::HirConstant {
            id: crate::hir::ConstantId(2),
            name: "DEPTH".to_string(),
            const_type: HirType::Nat(0),
            value: HirExpression::Literal(HirLiteral::Integer(16)),
            comments: vec![],
        };

        eval.register_constants(&[depth_const]);

        // DEPTH * 2 = 32
        let expr = HirExpression::Binary(HirBinaryExpr {
            op: HirBinaryOp::Mul,
            left: Box::new(HirExpression::GenericParam("DEPTH".to_string())),
            right: Box::new(HirExpression::Literal(HirLiteral::Integer(2))),
            is_trait_op: false,
            impl_style: ImplStyle::default(),
        });
        assert_eq!(eval.eval(&expr).unwrap(), ConstValue::Nat(32));
    }

    #[test]
    fn test_bound_param_takes_precedence_over_named_constant() {
        // When a parameter is both bound (during monomorphization) and exists
        // as a named constant, the bound value should take precedence
        let mut eval = ConstEvaluator::new();

        // const WIDTH: nat = 32;
        let width_const = crate::hir::HirConstant {
            id: crate::hir::ConstantId(3),
            name: "WIDTH".to_string(),
            const_type: HirType::Nat(0),
            value: HirExpression::Literal(HirLiteral::Integer(32)),
            comments: vec![],
        };
        eval.register_constants(&[width_const]);

        // But during monomorphization, WIDTH is bound to 64
        eval.bind("WIDTH".to_string(), ConstValue::Nat(64));

        // WIDTH should resolve to 64 (bound value), not 32 (constant)
        let expr = HirExpression::GenericParam("WIDTH".to_string());
        assert_eq!(eval.eval(&expr).unwrap(), ConstValue::Nat(64));
    }

    #[test]
    fn test_named_constant_with_computed_value() {
        // Test that constants with computed values are evaluated correctly
        let mut eval = ConstEvaluator::new();

        // const BITS: nat = 8 * 4;
        let bits_const = crate::hir::HirConstant {
            id: crate::hir::ConstantId(4),
            name: "BITS".to_string(),
            const_type: HirType::Nat(0),
            comments: vec![],
            value: HirExpression::Binary(HirBinaryExpr {
                op: HirBinaryOp::Mul,
                left: Box::new(HirExpression::Literal(HirLiteral::Integer(8))),
                right: Box::new(HirExpression::Literal(HirLiteral::Integer(4))),
                is_trait_op: false,
                impl_style: ImplStyle::default(),
            }),
        };

        eval.register_constants(&[bits_const]);

        // BITS should resolve to 32
        let expr = HirExpression::GenericParam("BITS".to_string());
        assert_eq!(eval.eval(&expr).unwrap(), ConstValue::Nat(32));
    }

    #[test]
    fn test_vhdl_log2() {
        let mut eval = ConstEvaluator::new();

        // log2(16) = 4.0
        let expr = HirExpression::Call(crate::hir::HirCallExpr {
            function: "log2".to_string(),
            type_args: vec![],
            named_type_args: IndexMap::new(),
            args: vec![HirExpression::Literal(HirLiteral::Integer(16))],
            impl_style: crate::hir::ImplStyle::default(),
        });
        assert_eq!(eval.eval(&expr).unwrap(), ConstValue::Float(4.0));
    }

    #[test]
    fn test_vhdl_ceil() {
        let mut eval = ConstEvaluator::new();

        // ceil(3.2) = 4
        let expr = HirExpression::Call(crate::hir::HirCallExpr {
            function: "ceil".to_string(),
            type_args: vec![],
            named_type_args: IndexMap::new(),
            args: vec![HirExpression::Literal(HirLiteral::Float(3.2))],
            impl_style: crate::hir::ImplStyle::default(),
        });
        assert_eq!(eval.eval(&expr).unwrap(), ConstValue::Nat(4));
    }

    #[test]
    fn test_vhdl_real_conversion() {
        let mut eval = ConstEvaluator::new();

        // real(42) = 42.0
        let expr = HirExpression::Call(crate::hir::HirCallExpr {
            function: "real".to_string(),
            type_args: vec![],
            named_type_args: IndexMap::new(),
            args: vec![HirExpression::Literal(HirLiteral::Integer(42))],
            impl_style: crate::hir::ImplStyle::default(),
        });
        assert_eq!(eval.eval(&expr).unwrap(), ConstValue::Float(42.0));
    }

    #[test]
    fn test_vhdl_integer_conversion() {
        let mut eval = ConstEvaluator::new();

        // integer(3.7) = 3 (truncate toward zero)
        let expr = HirExpression::Call(crate::hir::HirCallExpr {
            function: "integer".to_string(),
            type_args: vec![],
            named_type_args: IndexMap::new(),
            args: vec![HirExpression::Literal(HirLiteral::Float(3.7))],
            impl_style: crate::hir::ImplStyle::default(),
        });
        assert_eq!(eval.eval(&expr).unwrap(), ConstValue::Int(3));
    }

    #[test]
    fn test_vhdl_integer_log2_real_chain() {
        // integer(log2(real(16))) = 4 — common VHDL pattern
        let mut eval = ConstEvaluator::new();

        let real_call = HirExpression::Call(crate::hir::HirCallExpr {
            function: "real".to_string(),
            type_args: vec![],
            named_type_args: IndexMap::new(),
            args: vec![HirExpression::Literal(HirLiteral::Integer(16))],
            impl_style: crate::hir::ImplStyle::default(),
        });
        let log2_call = HirExpression::Call(crate::hir::HirCallExpr {
            function: "log2".to_string(),
            type_args: vec![],
            named_type_args: IndexMap::new(),
            args: vec![real_call],
            impl_style: crate::hir::ImplStyle::default(),
        });
        let integer_call = HirExpression::Call(crate::hir::HirCallExpr {
            function: "integer".to_string(),
            type_args: vec![],
            named_type_args: IndexMap::new(),
            args: vec![log2_call],
            impl_style: crate::hir::ImplStyle::default(),
        });

        assert_eq!(eval.eval(&integer_call).unwrap(), ConstValue::Int(4));
    }

    #[test]
    fn test_vhdl_ceil_log2_real_chain() {
        // natural(ceil(log2(real(SLAVE_COUNT)))) — SPI master pattern
        let mut eval = ConstEvaluator::new();
        eval.bind("SLAVE_COUNT".to_string(), ConstValue::Nat(4));

        let real_call = HirExpression::Call(crate::hir::HirCallExpr {
            function: "real".to_string(),
            type_args: vec![],
            named_type_args: IndexMap::new(),
            args: vec![HirExpression::GenericParam("SLAVE_COUNT".to_string())],
            impl_style: crate::hir::ImplStyle::default(),
        });
        let log2_call = HirExpression::Call(crate::hir::HirCallExpr {
            function: "log2".to_string(),
            type_args: vec![],
            named_type_args: IndexMap::new(),
            args: vec![real_call],
            impl_style: crate::hir::ImplStyle::default(),
        });
        let ceil_call = HirExpression::Call(crate::hir::HirCallExpr {
            function: "ceil".to_string(),
            type_args: vec![],
            named_type_args: IndexMap::new(),
            args: vec![log2_call],
            impl_style: crate::hir::ImplStyle::default(),
        });

        assert_eq!(eval.eval(&ceil_call).unwrap(), ConstValue::Nat(2));
    }

    #[test]
    fn test_vhdl_integer_log2_real_plus_one() {
        // integer(log2(real(16))) + 1 = 5 — UART c_tx_div_width pattern
        // Tests mixed Int/Nat arithmetic (integer() returns Int, literal is Nat)
        let mut eval = ConstEvaluator::new();

        let real_call = HirExpression::Call(crate::hir::HirCallExpr {
            function: "real".to_string(),
            type_args: vec![],
            named_type_args: IndexMap::new(),
            args: vec![HirExpression::Literal(HirLiteral::Integer(16))],
            impl_style: crate::hir::ImplStyle::default(),
        });
        let log2_call = HirExpression::Call(crate::hir::HirCallExpr {
            function: "log2".to_string(),
            type_args: vec![],
            named_type_args: IndexMap::new(),
            args: vec![real_call],
            impl_style: crate::hir::ImplStyle::default(),
        });
        let integer_call = HirExpression::Call(crate::hir::HirCallExpr {
            function: "integer".to_string(),
            type_args: vec![],
            named_type_args: IndexMap::new(),
            args: vec![log2_call],
            impl_style: crate::hir::ImplStyle::default(),
        });

        // integer(log2(real(16))) + 1 — Int(4) + Nat(1) needs coercion
        let plus_one = HirExpression::Binary(HirBinaryExpr {
            op: HirBinaryOp::Add,
            left: Box::new(integer_call),
            right: Box::new(HirExpression::Literal(HirLiteral::Integer(1))),
            is_trait_op: false,
            impl_style: ImplStyle::default(),
        });

        assert_eq!(eval.eval(&plus_one).unwrap(), ConstValue::Int(5));
    }
}
