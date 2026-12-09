//! Type Flattening Utilities
//!
//! This module provides the single source of truth for flattening composite types
//! (structs, vectors, arrays, enums, unions) into scalar components.
//!
//! **Purpose:** Ensure consistent flattening logic across all compiler passes.
//! All struct/vector expansion should use this module, not duplicate the logic.
//!
//! **Usage:**
//! - HIR→MIR transformation: Use to flatten ports and signals
//! - Assignment expansion: Use to expand struct assignments into field assignments
//! - Expression resolution: Use to resolve field access paths
//!
//! **Invariant:** After HIR→MIR transformation using this module, MIR should contain
//! ONLY scalar types in ports and signals (no DataType::Struct, etc.).

use crate::mir::{
    Assignment, AssignmentKind, ClockDomainId, DataType, Expression, ExpressionKind, LValue, Port,
    PortDirection, PortId, Signal, SignalId, StructType, Value,
};
use crate::signal_naming::FIELD_SEPARATOR;
use skalp_frontend::span::SourceSpan;

// Work item for iterative port flattening
struct PortWorkItem {
    name: String,
    port_type: DataType,
    field_path: Vec<String>,
}

// Work item for iterative signal flattening
struct SignalWorkItem {
    name: String,
    signal_type: DataType,
    initial: Option<Value>,
    field_path: Vec<String>,
}

/// Information about a flattened field
#[derive(Debug, Clone)]
pub struct FlattenedField {
    /// Unique ID for this flattened field (PortId or SignalId)
    pub id: u32,
    /// Path from root to this field (e.g., ["position", "x"])
    pub field_path: Vec<String>,
    /// The leaf scalar type of this field
    pub leaf_type: DataType,
}

/// Type flattener - handles all composite type expansion
pub struct TypeFlattener {
    next_id: u32,
}

impl TypeFlattener {
    /// Create a new type flattener with starting ID
    pub fn new(starting_id: u32) -> Self {
        Self {
            next_id: starting_id,
        }
    }

    /// Check if a type is a scalar type (no composite structure)
    ///
    /// Scalar types include: Bit, Bool, Logic, Int, Nat, Clock, Reset, Event, Float*
    /// These can be used as array elements without further flattening.
    fn is_scalar_type(data_type: &DataType) -> bool {
        matches!(
            data_type,
            DataType::Bit(_)
                | DataType::Bool
                | DataType::Logic(_)
                | DataType::Int(_)
                | DataType::Nat(_)
                | DataType::Clock { .. }
                | DataType::Reset { .. }
                | DataType::Event
                | DataType::Float16
                | DataType::Float32
                | DataType::Float64
                | DataType::BitParam { .. }
                | DataType::LogicParam { .. }
                | DataType::IntParam { .. }
                | DataType::NatParam { .. }
        )
    }

    /// Check if we should preserve an array structure instead of flattening it
    ///
    /// Arrays of scalar types should be preserved to allow synthesis tools
    /// to choose optimal implementation (MUX trees, distributed RAM, block RAM, etc.)
    fn should_preserve_array(element_type: &DataType) -> bool {
        Self::is_scalar_type(element_type)
    }

    /// Get the bit width of a scalar data type, or None for non-scalar types.
    pub fn get_scalar_width(data_type: &DataType) -> Option<u32> {
        match data_type {
            DataType::Bit(w) | DataType::Logic(w) | DataType::Int(w) | DataType::Nat(w) => {
                Some(*w as u32)
            }
            DataType::Bool | DataType::Clock { .. } | DataType::Reset { .. } | DataType::Event => {
                Some(1)
            }
            DataType::Float16 => Some(16),
            DataType::Float32 => Some(32),
            DataType::Float64 => Some(64),
            DataType::BitParam { default, .. }
            | DataType::LogicParam { default, .. }
            | DataType::IntParam { default, .. }
            | DataType::NatParam { default, .. } => Some(*default as u32),
            _ => None,
        }
    }

    /// Flatten a port with composite type into multiple scalar ports
    ///
    /// # Arguments
    /// * `base_name` - Base name for the port (e.g., "vertex")
    /// * `port_type` - Type to flatten (may be composite or scalar)
    /// * `direction` - Port direction (Input/Output/InOut)
    /// * `physical_constraints` - Optional physical constraints
    ///
    /// # Returns
    /// * Vector of flattened ports (all scalar types)
    /// * Vector of flattened field metadata
    ///
    /// # Example
    /// ```ignore
    /// struct Point { x: bit[32], y: bit[32] }
    /// Input: base_name="pos", port_type=Struct(Point)
    /// Output: [Port("pos_x", Bit(32)), Port("pos_y", Bit(32))]
    /// ```
    pub fn flatten_port(
        &mut self,
        base_name: &str,
        port_type: &DataType,
        direction: PortDirection,
        physical_constraints: Option<skalp_frontend::hir::PhysicalConstraints>,
    ) -> (Vec<Port>, Vec<FlattenedField>) {
        self.flatten_port_with_span(base_name, port_type, direction, physical_constraints, None)
    }

    /// Flatten a port with composite type into multiple scalar ports, with source span
    ///
    /// # Arguments
    /// * `base_name` - Base name for the port (e.g., "vertex")
    /// * `port_type` - Type to flatten (may be composite or scalar)
    /// * `direction` - Port direction (Input/Output/InOut)
    /// * `physical_constraints` - Optional physical constraints
    /// * `span` - Optional source span (propagated to all flattened ports)
    ///
    /// # Returns
    /// * Vector of flattened ports (all scalar types)
    /// * Vector of flattened field metadata
    pub fn flatten_port_with_span(
        &mut self,
        base_name: &str,
        port_type: &DataType,
        direction: PortDirection,
        physical_constraints: Option<skalp_frontend::hir::PhysicalConstraints>,
        span: Option<SourceSpan>,
    ) -> (Vec<Port>, Vec<FlattenedField>) {
        let mut ports = Vec::new();
        let mut fields = Vec::new();
        self.flatten_port_iterative(
            base_name,
            port_type,
            direction,
            physical_constraints.as_ref(),
            span,
            vec![],
            &mut ports,
            &mut fields,
        );
        (ports, fields)
    }

    /// Flatten a signal with composite type into multiple scalar signals
    ///
    /// # Arguments
    /// * `base_name` - Base name for the signal
    /// * `signal_type` - Type to flatten
    /// * `initial` - Optional initial value
    /// * `clock_domain` - Optional clock domain
    /// * `span` - Optional source span (propagated to all flattened signals)
    ///
    /// # Returns
    /// * Vector of flattened signals (all scalar types)
    /// * Vector of flattened field metadata
    pub fn flatten_signal(
        &mut self,
        base_name: &str,
        signal_type: &DataType,
        initial: Option<Value>,
        clock_domain: Option<ClockDomainId>,
    ) -> (Vec<Signal>, Vec<FlattenedField>) {
        self.flatten_signal_with_span(base_name, signal_type, initial, clock_domain, None, false)
    }

    /// Flatten a signal with composite type into multiple scalar signals, with source span
    ///
    /// # Arguments
    /// * `base_name` - Base name for the signal
    /// * `signal_type` - Type to flatten
    /// * `initial` - Optional initial value
    /// * `clock_domain` - Optional clock domain
    /// * `span` - Optional source span (propagated to all flattened signals)
    ///
    /// # Returns
    /// * Vector of flattened signals (all scalar types)
    /// * Vector of flattened field metadata
    pub fn flatten_signal_with_span(
        &mut self,
        base_name: &str,
        signal_type: &DataType,
        initial: Option<Value>,
        clock_domain: Option<ClockDomainId>,
        span: Option<SourceSpan>,
        is_memory: bool,
    ) -> (Vec<Signal>, Vec<FlattenedField>) {
        let mut signals = Vec::new();
        let mut fields = Vec::new();
        self.flatten_signal_iterative(
            base_name,
            signal_type,
            initial,
            clock_domain,
            span,
            vec![],
            &mut signals,
            &mut fields,
            is_memory,
        );
        (signals, fields)
    }

    /// Get the flattened field name for a field access path
    ///
    /// # Arguments
    /// * `base_name` - Base signal/port name
    /// * `field_chain` - Chain of field accesses (e.g., ["position", "x"])
    ///
    /// # Returns
    /// Flattened name following naming convention (e.g., "vertex_position_x")
    ///
    /// # Example
    /// ```ignore
    /// get_field_path("vertex", &["position", "x"]) → "vertex_position_x"
    /// ```
    pub fn get_field_path(base_name: &str, field_chain: &[String]) -> String {
        if field_chain.is_empty() {
            base_name.to_string()
        } else {
            format!(
                "{}{}{}",
                base_name,
                FIELD_SEPARATOR,
                field_chain.join(FIELD_SEPARATOR)
            )
        }
    }

    /// Expand a struct assignment into multiple field-level assignments
    ///
    /// # Arguments
    /// * `lhs` - Left-hand side (must be struct-typed)
    /// * `rhs` - Right-hand side expression
    /// * `struct_type` - The struct type being assigned
    /// * `kind` - Assignment kind (blocking/non-blocking)
    /// * `flattened_fields` - Metadata about flattened fields
    ///
    /// # Returns
    /// Vector of field-level assignments
    ///
    /// # Example
    /// ```ignore
    /// // Input: point = other_point
    /// // Output: [point_x = other_point_x, point_y = other_point_y]
    /// ```
    pub fn expand_struct_assignment(
        lhs: &LValue,
        rhs: &Expression,
        struct_type: &StructType,
        kind: AssignmentKind,
        flattened_fields: &[FlattenedField],
    ) -> Vec<Assignment> {
        let mut assignments = Vec::new();

        // Get base names for LHS and RHS
        let lhs_base = Self::get_lvalue_base_name(lhs);
        let rhs_base = Self::get_expression_base_name(rhs);

        // Create assignment for each flattened field
        for field_info in flattened_fields {
            let field_path_str = field_info.field_path.join(FIELD_SEPARATOR);

            // Create LHS for this field
            let lhs_field_name = if field_path_str.is_empty() {
                lhs_base.clone()
            } else {
                format!("{}{}{}", lhs_base, FIELD_SEPARATOR, field_path_str)
            };

            // Create RHS for this field
            let rhs_field_name = if field_path_str.is_empty() {
                rhs_base.clone()
            } else {
                format!("{}{}{}", rhs_base, FIELD_SEPARATOR, field_path_str)
            };

            // Create the field assignment
            // Note: We create LValue::Signal with the computed SignalId
            // This assumes the signal has already been created during signal flattening
            let lhs_field = LValue::Signal(SignalId(field_info.id));

            // For RHS, we create a reference to the flattened RHS signal
            // TODO(Bug #76): Use proper type from field_info.leaf_type instead of Unknown
            let rhs_field = Expression::with_unknown_type(ExpressionKind::Ref(LValue::Signal(
                SignalId(field_info.id),
            )));

            assignments.push(Assignment {
                lhs: lhs_field,
                rhs: rhs_field,
                kind,
                span: None,
            });
        }

        assignments
    }

    // ========================================================================
    // Private helper methods
    // ========================================================================

    /// Iteratively flatten a port into scalar components using explicit work stack
    /// (Rewritten from recursion to avoid stack overflow on deeply nested types)
    #[allow(clippy::too_many_arguments)]
    fn flatten_port_iterative(
        &mut self,
        name: &str,
        port_type: &DataType,
        direction: PortDirection,
        physical_constraints: Option<&skalp_frontend::hir::PhysicalConstraints>,
        span: Option<SourceSpan>,
        field_path: Vec<String>,
        ports: &mut Vec<Port>,
        fields: &mut Vec<FlattenedField>,
    ) {
        // Use explicit work stack instead of call stack
        let mut work_stack = vec![PortWorkItem {
            name: name.to_string(),
            port_type: port_type.clone(),
            field_path,
        }];

        while let Some(work) = work_stack.pop() {
            match &work.port_type {
                DataType::Struct(struct_type) => {
                    // Push all struct fields onto work stack (in reverse order to maintain order)
                    for field in struct_type.fields.iter().rev() {
                        let field_name = format!("{}{}{}", work.name, FIELD_SEPARATOR, field.name);
                        let mut new_path = work.field_path.clone();
                        new_path.push(field.name.clone());
                        work_stack.push(PortWorkItem {
                            name: field_name,
                            port_type: field.field_type.clone(),
                            field_path: new_path,
                        });
                    }
                }
                DataType::Vec2(element_type)
                | DataType::Vec3(element_type)
                | DataType::Vec4(element_type) => {
                    // Expand vector types into components
                    let components: Vec<&str> = match &work.port_type {
                        DataType::Vec2(_) => vec!["x", "y"],
                        DataType::Vec3(_) => vec!["x", "y", "z"],
                        DataType::Vec4(_) => vec!["x", "y", "z", "w"],
                        _ => unreachable!(),
                    };

                    // Push in reverse order to maintain component order
                    for component in components.into_iter().rev() {
                        let comp_name = format!("{}{}{}", work.name, FIELD_SEPARATOR, component);
                        let mut new_path = work.field_path.clone();
                        new_path.push(component.to_string());
                        work_stack.push(PortWorkItem {
                            name: comp_name,
                            port_type: (**element_type).clone(),
                            field_path: new_path,
                        });
                    }
                }
                DataType::Array(element_type, size) => {
                    // Preserve arrays of scalar types for synthesis flexibility
                    if Self::should_preserve_array(element_type) {
                        // Keep array intact - create port with array type
                        self.create_leaf_port(
                            &work.name,
                            &work.port_type,
                            direction,
                            physical_constraints,
                            span.clone(),
                            work.field_path,
                            ports,
                            fields,
                        );
                    } else {
                        // Arrays of composite types get flattened
                        // Push in reverse order to maintain index order
                        for i in (0..*size).rev() {
                            let elem_name = format!("{}_{}", work.name, i);
                            let mut new_path = work.field_path.clone();
                            new_path.push(i.to_string());
                            work_stack.push(PortWorkItem {
                                name: elem_name,
                                port_type: (**element_type).clone(),
                                field_path: new_path,
                            });
                        }
                    }
                }
                DataType::Enum(enum_type) => {
                    // Enums expand to their base type
                    work_stack.push(PortWorkItem {
                        name: work.name,
                        port_type: enum_type.base_type.clone(),
                        field_path: work.field_path,
                    });
                }
                DataType::Union(union_type) => {
                    // Unions expand to largest field (first field for now)
                    if let Some(first_field) = union_type.fields.first() {
                        work_stack.push(PortWorkItem {
                            name: work.name,
                            port_type: first_field.field_type.clone(),
                            field_path: work.field_path,
                        });
                    } else {
                        // Empty union - treat as 1-bit
                        self.create_leaf_port(
                            &work.name,
                            &DataType::Bit(1),
                            direction,
                            physical_constraints,
                            span.clone(),
                            work.field_path,
                            ports,
                            fields,
                        );
                    }
                }
                _ => {
                    // Leaf scalar type - create actual port
                    self.create_leaf_port(
                        &work.name,
                        &work.port_type,
                        direction,
                        physical_constraints,
                        span.clone(),
                        work.field_path,
                        ports,
                        fields,
                    );
                }
            }
        }
    }

    /// Create a leaf port (scalar type)
    #[allow(clippy::too_many_arguments)]
    fn create_leaf_port(
        &mut self,
        name: &str,
        port_type: &DataType,
        direction: PortDirection,
        physical_constraints: Option<&skalp_frontend::hir::PhysicalConstraints>,
        span: Option<SourceSpan>,
        field_path: Vec<String>,
        ports: &mut Vec<Port>,
        fields: &mut Vec<FlattenedField>,
    ) {
        let port_id = PortId(self.next_id);
        self.next_id += 1;

        let port = Port {
            id: port_id,
            name: name.to_string(),
            direction,
            port_type: port_type.clone(),
            clock_domain_name: None, // stamped by hir_to_mir from the HIR annotation
            physical_constraints: physical_constraints.cloned(),
            span,
            detection_config: None, // Will be set by hir_to_mir if annotated
        };
        ports.push(port);

        fields.push(FlattenedField {
            id: port_id.0,
            field_path,
            leaf_type: port_type.clone(),
        });
    }

    /// Iteratively flatten a signal into scalar components using explicit work stack
    /// (Rewritten from recursion to avoid stack overflow on deeply nested types)
    #[allow(clippy::too_many_arguments)]
    fn flatten_signal_iterative(
        &mut self,
        name: &str,
        signal_type: &DataType,
        initial: Option<Value>,
        clock_domain: Option<ClockDomainId>,
        span: Option<SourceSpan>,
        field_path: Vec<String>,
        signals: &mut Vec<Signal>,
        fields: &mut Vec<FlattenedField>,
        is_memory: bool,
    ) {
        // Use explicit work stack instead of call stack
        let mut work_stack = vec![SignalWorkItem {
            name: name.to_string(),
            signal_type: signal_type.clone(),
            initial,
            field_path,
        }];

        while let Some(work) = work_stack.pop() {
            match &work.signal_type {
                DataType::Struct(struct_type) => {
                    // Push all struct fields onto work stack (in reverse order to maintain order)
                    for field in struct_type.fields.iter().rev() {
                        let field_name = format!("{}{}{}", work.name, FIELD_SEPARATOR, field.name);
                        let mut new_path = work.field_path.clone();
                        new_path.push(field.name.clone());
                        work_stack.push(SignalWorkItem {
                            name: field_name,
                            signal_type: field.field_type.clone(),
                            initial: None, // Don't propagate initial value for struct fields
                            field_path: new_path,
                        });
                    }
                }
                DataType::Vec2(element_type)
                | DataType::Vec3(element_type)
                | DataType::Vec4(element_type) => {
                    // Expand vector types into components
                    let components: Vec<&str> = match &work.signal_type {
                        DataType::Vec2(_) => vec!["x", "y"],
                        DataType::Vec3(_) => vec!["x", "y", "z"],
                        DataType::Vec4(_) => vec!["x", "y", "z", "w"],
                        _ => unreachable!(),
                    };

                    // Push in reverse order to maintain component order
                    for component in components.into_iter().rev() {
                        let comp_name = format!("{}{}{}", work.name, FIELD_SEPARATOR, component);
                        let mut new_path = work.field_path.clone();
                        new_path.push(component.to_string());
                        work_stack.push(SignalWorkItem {
                            name: comp_name,
                            signal_type: (**element_type).clone(),
                            initial: None,
                            field_path: new_path,
                        });
                    }
                }
                DataType::Array(element_type, size) => {
                    // Only preserve scalar arrays for memory signals (BRAM/SRAM synthesis)
                    // Non-memory scalar arrays expand into individual signals for combinational use
                    if is_memory && Self::should_preserve_array(element_type) {
                        // Keep array intact - create signal with array type
                        self.create_leaf_signal(
                            &work.name,
                            &work.signal_type,
                            work.initial,
                            clock_domain,
                            span.clone(),
                            work.field_path,
                            signals,
                            fields,
                        );
                    } else {
                        // Arrays of composite types get flattened
                        // Push in reverse order to maintain index order
                        for i in (0..*size).rev() {
                            let elem_name = format!("{}_{}", work.name, i);
                            let mut new_path = work.field_path.clone();
                            new_path.push(i.to_string());
                            work_stack.push(SignalWorkItem {
                                name: elem_name,
                                signal_type: (**element_type).clone(),
                                initial: None,
                                field_path: new_path,
                            });
                        }
                    }
                }
                DataType::Enum(enum_type) => {
                    // Enums expand to their base type
                    work_stack.push(SignalWorkItem {
                        name: work.name,
                        signal_type: enum_type.base_type.clone(),
                        initial: work.initial,
                        field_path: work.field_path,
                    });
                }
                DataType::Union(union_type) => {
                    // Unions expand to largest field (first field for now)
                    if let Some(first_field) = union_type.fields.first() {
                        work_stack.push(SignalWorkItem {
                            name: work.name,
                            signal_type: first_field.field_type.clone(),
                            initial: work.initial,
                            field_path: work.field_path,
                        });
                    } else {
                        // Empty union - treat as 1-bit
                        self.create_leaf_signal(
                            &work.name,
                            &DataType::Bit(1),
                            work.initial,
                            clock_domain,
                            span.clone(),
                            work.field_path,
                            signals,
                            fields,
                        );
                    }
                }
                _ => {
                    // Leaf scalar type - create actual signal
                    self.create_leaf_signal(
                        &work.name,
                        &work.signal_type,
                        work.initial,
                        clock_domain,
                        span.clone(),
                        work.field_path,
                        signals,
                        fields,
                    );
                }
            }
        }
    }

    /// Create a leaf signal (scalar type)
    #[allow(clippy::too_many_arguments)]
    fn create_leaf_signal(
        &mut self,
        name: &str,
        signal_type: &DataType,
        initial: Option<Value>,
        clock_domain: Option<ClockDomainId>,
        span: Option<SourceSpan>,
        field_path: Vec<String>,
        signals: &mut Vec<Signal>,
        fields: &mut Vec<FlattenedField>,
    ) {
        let signal_id = SignalId(self.next_id);
        self.next_id += 1;

        let signal = Signal {
            id: signal_id,
            name: name.to_string(),
            signal_type: signal_type.clone(),
            initial,
            clock_domain,
            clock_domain_name: None, // stamped by hir_to_mir from the HIR annotation
            span,
            memory_config: None,
            trace_config: None,
            cdc_config: None,
            path_exception: None,
            breakpoint_config: None,
            power_config: None,
            safety_context: None,
            detection_config: None,
            power_domain: None,
        };
        signals.push(signal);

        fields.push(FlattenedField {
            id: signal_id.0,
            field_path,
            leaf_type: signal_type.clone(),
        });
    }

    /// Extract base name from an LValue
    fn get_lvalue_base_name(lvalue: &LValue) -> String {
        match lvalue {
            LValue::Signal(id) => format!("signal_{}", id.0),
            LValue::Variable(id) => format!("var_{}", id.0),
            LValue::Port(id) => format!("port_{}", id.0),
            LValue::BitSelect { base, .. } => Self::get_lvalue_base_name(base),
            LValue::RangeSelect { base, .. } => Self::get_lvalue_base_name(base),
            LValue::Concat(_) => "concat".to_string(),
        }
    }

    /// Extract base name from an Expression
    fn get_expression_base_name(expr: &Expression) -> String {
        match &expr.kind {
            ExpressionKind::Ref(lvalue) => Self::get_lvalue_base_name(lvalue),
            ExpressionKind::Literal(_) => "literal".to_string(),
            ExpressionKind::Binary { .. } => "binary".to_string(),
            ExpressionKind::Unary { .. } => "unary".to_string(),
            ExpressionKind::Conditional { .. } => "cond".to_string(),
            ExpressionKind::Concat(_) => "concat".to_string(),
            ExpressionKind::Replicate { .. } => "replicate".to_string(),
            ExpressionKind::FunctionCall { name, .. } => name.clone(),
            ExpressionKind::Cast { expr, .. } => Self::get_expression_base_name(expr),
            // BUG FIX #85: Handle tuple/field access
            ExpressionKind::TupleFieldAccess { base, index } => {
                format!("{}.{}", Self::get_expression_base_name(base), index)
            }
            ExpressionKind::FieldAccess { base, field } => {
                format!("{}.{}", Self::get_expression_base_name(base), field)
            }
        }
    }
}

impl Default for TypeFlattener {
    fn default() -> Self {
        Self::new(0)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_flatten_simple_struct() {
        let mut flattener = TypeFlattener::new(0);

        let struct_type = StructType {
            name: "Point".to_string(),
            fields: vec![
                crate::mir::StructField {
                    name: "x".to_string(),
                    field_type: DataType::Bit(32),
                },
                crate::mir::StructField {
                    name: "y".to_string(),
                    field_type: DataType::Bit(32),
                },
            ],
            packed: false,
        };

        let (ports, fields) = flattener.flatten_port(
            "pos",
            &DataType::Struct(Box::new(struct_type)),
            PortDirection::Input,
            None,
        );

        assert_eq!(ports.len(), 2);
        // Double underscore separator to avoid collision with user-defined names
        assert_eq!(ports[0].name, "pos__x");
        assert_eq!(ports[1].name, "pos__y");
        assert_eq!(fields.len(), 2);
        assert_eq!(fields[0].field_path, vec!["x"]);
        assert_eq!(fields[1].field_path, vec!["y"]);
    }

    #[test]
    fn test_flatten_vec3() {
        let mut flattener = TypeFlattener::new(0);

        let (signals, fields) = flattener.flatten_signal(
            "velocity",
            &DataType::Vec3(Box::new(DataType::Bit(32))),
            None,
            None,
        );

        assert_eq!(signals.len(), 3);
        // Double underscore separator to avoid collision with user-defined names
        assert_eq!(signals[0].name, "velocity__x");
        assert_eq!(signals[1].name, "velocity__y");
        assert_eq!(signals[2].name, "velocity__z");
        assert_eq!(fields.len(), 3);
    }

    #[test]
    fn test_field_path() {
        let path =
            TypeFlattener::get_field_path("vertex", &["position".to_string(), "x".to_string()]);
        // Double underscore separator to avoid collision with user-defined names
        assert_eq!(path, "vertex__position__x");

        let path2 = TypeFlattener::get_field_path("data", &[]);
        assert_eq!(path2, "data");
    }
}
