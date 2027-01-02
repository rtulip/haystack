use std::{
    assert_eq, collections::HashMap, fmt::Write, format, matches, todo, unreachable, vec, writeln,
};

use crate::{
    lex::token::Token,
    parse::statement::ExternInclude,
    typecheck::{
        expr::{Expr, ExprKind, MatchCase, MatchExpr, MatchPattern, Place, PlaceProjection, Var},
        types::{
            typ::{BuiltinType, FunctionType, Mutability, StackState, Type},
            type_id::{EnumId, StructId, TypeId},
        },
        typestore::{MemberAccess, TypeStore},
        LoweredWorld, ProgramExternInfo, TypedFunction,
    },
};

#[derive(Debug)]
struct ReturnInfo {
    tid: TypeId,
    output: StackState,
}

pub struct CCodeGen<'a, 'src, W>
where
    W: Write,
{
    typestore: &'a mut TypeStore<Token<'src>>,
    types: &'a Vec<TypeId>,
    fns: &'a [(Var, TypedFunction<'src>)],
    externs: &'a ProgramExternInfo<'src>,
    w: &'a mut W,
    ident_count: usize,
    type_lookup: HashMap<Var, TypeId>,
    representations: &'a HashMap<TypeId, TypeId>,
}

impl<'a, 'src, W> CCodeGen<'a, 'src, W>
where
    W: Write,
{
    fn format_stack_ident(n: usize) -> String {
        format!("anon_{n}")
    }

    fn format_enum_id(&self, eid: EnumId, tid: TypeId) -> String {
        let tid = *self.representations.get(&tid).unwrap();
        format!("haystack_enum_{}_{}", eid.0, tid.0)
    }

    #[track_caller]
    fn format_enum_tag(&self, eid: EnumId, tid: TypeId, tag: usize) -> String {
        let tid = *self.representations.get(&tid).expect(&format!(
            "Each type id should have a cannonical representation: {}",
            std::panic::Location::caller()
        ));
        format!("{}_variant_{tag}", self.format_enum_id(eid, tid))
    }

    fn format_struct_id(&self, sid: StructId, tid: TypeId) -> String {
        let tid = *self.representations.get(&tid).unwrap();
        format!("haystack_struct_{}_{}", sid.0, tid.0)
    }

    fn format_tuple_id(&self, tid: TypeId) -> String {
        let tid = *self.representations.get(&tid).unwrap();
        format!("haystack_tuple_{}", tid.0)
    }

    fn format_tid(tid: TypeId) -> String {
        format!("tid_{}", tid.0)
    }

    fn format_function_input(tid: TypeId) -> String {
        format!("{}_input", Self::format_tid(tid))
    }

    fn format_function_output(tid: TypeId) -> String {
        format!("{}_output", Self::format_tid(tid))
    }

    fn format_metatype(tid: TypeId) -> String {
        format!("TYPE_{}", tid.0)
    }

    fn format_metatype_tid() -> String {
        String::from("metatype")
    }

    fn format_var(var: Var) -> String {
        format!("haystack_var_{}", var.0)
    }

    fn format_projection(proj: &PlaceProjection<'_>) -> String {
        match proj {
            PlaceProjection::Named(_) => unreachable!("Should have been lowered to indexed access"),
            PlaceProjection::Indexed(idx, member_access) => {
                let access = match member_access {
                    MemberAccess::Direct => ".",
                    MemberAccess::Indirect => "->",
                };
                format!("{access}_{idx}")
            }
        }
    }

    fn format_projections(projections: &[PlaceProjection<'_>]) -> String {
        let mut s = String::new();
        for proj in projections {
            s = format!("{s}{}", Self::format_projection(proj));
        }

        s
    }

    fn format_place(place: &Place) -> String {
        format!(
            "{}{}",
            Self::format_var(place.base),
            Self::format_projections(&place.projections)
        )
    }

    fn generate_extern_include(&mut self, include: &ExternInclude) -> std::fmt::Result {
        if include.include.lexeme.starts_with('<') && include.include.lexeme.ends_with('>') {
            writeln!(self.w, "#include {}", include.include.lexeme)
        } else {
            writeln!(self.w, "#include \"{}\"", include.include.lexeme)
        }
    }

    fn generate_extern_includes(&mut self, includes: &[ExternInclude<'_>]) -> std::fmt::Result {
        for include in includes {
            self.generate_extern_include(include)?;
        }
        Ok(())
    }

    fn forward_declare_tid(&mut self, tid: &TypeId) -> std::fmt::Result {
        match self.typestore.get(*tid).unwrap() {
            Type::TypeVar(_) => todo!(),
            Type::RigidTypeVar(_) => todo!(),
            Type::Builtin(_) => (),
            Type::Extern(_) => (),
            Type::Function(f) => {
                if !f.input.is_empty() {
                    writeln!(self.w, "struct {};", Self::format_function_input(*tid))?;
                }

                if f.output.is_reachable() && !f.output.reachable().is_empty() {
                    writeln!(self.w, "struct {};", Self::format_function_output(*tid))?;
                }
            }
            Type::Pointer(_) => (),
            Type::Struct(s) => {
                writeln!(self.w, "struct {};", self.format_struct_id(s.sid, *tid))?;
            }
            Type::Enum(e) => {
                writeln!(self.w, "struct {};", self.format_enum_id(e.eid, *tid))?;
            }
            Type::Tuple(_) => {
                writeln!(self.w, "struct {};", self.format_tuple_id(*tid))?;
            }
            Type::Variant(_) => (),
            Type::Type(_) => (),
            Type::Projection(_) => todo!(),
        }
        Ok(())
    }

    fn format_mutability(mutability: Mutability) -> &'static str {
        match mutability {
            Mutability::Mutable => "",
            Mutability::Const => "const ",
        }
    }

    fn format_c_compat_type(&self, tid: TypeId) -> String {
        match self.typestore.get(tid).unwrap() {
            Type::Builtin(b) => match b {
                BuiltinType::U8 => "uint8_t".to_string(),
                BuiltinType::U64 => "uint64_t".to_string(),
                BuiltinType::Bool => "bool".to_string(),
                BuiltinType::Char => "char".to_string(),
                BuiltinType::CVarArgs => "...".to_string(),
            },
            Type::Function(_) => todo!(),
            Type::Pointer(p) => {
                let modifier = Self::format_mutability(p.mutability);
                format!("{modifier}{}*", self.format_c_compat_type(p.tid))
            }
            Type::Extern(etid) => String::from(
                *self
                    .externs
                    .types
                    .get(etid)
                    .expect("Extern types should be resolveable"),
            ),
            ty => unreachable!("{ty:?}"),
        }
    }

    fn format_c_compat_args(&self, tids: &[TypeId]) -> String {
        if tids.is_empty() {
            return String::new();
        }

        if tids.len() == 1 {
            return self.format_c_compat_type(tids[0]);
        }

        let mut output = self.format_c_compat_type(tids[0]);

        for tid in &tids[1..] {
            output = format!("{output}, {}", self.format_c_compat_type(*tid));
        }

        output
    }

    fn declare_extern_fn(&mut self, name: &str, tid: TypeId) -> std::fmt::Result {
        let FunctionType { input, output } = self.get_stack_effect(tid);

        let out_ty = match output {
            StackState::Reachable(output) => match output.len() {
                0 => String::from("void"),
                1 => Self::format_c_compat_type(self, output[0]),
                _ => unreachable!("Extern fns can't return more than 1 value"),
            },
            StackState::Unreachable => String::from("void"),
        };

        writeln!(
            self.w,
            "extern {out_ty} {name}({});",
            Self::format_c_compat_args(self, &input)
        )?;
        Ok(())
    }

    fn declare_extern_const(&mut self, var: Var, name: &str, tid: TypeId) -> std::fmt::Result {
        writeln!(
            self.w,
            "static const {} {} = {name};",
            Self::format_c_compat_type(self, tid),
            Self::format_var(var),
        )?;
        Ok(())
    }

    fn declare_externs(
        &mut self,
        extern_fns: &'a [(Var, &'src str, TypeId)],
        extern_consts: &'a [(Var, &'src str, TypeId)],
    ) -> std::fmt::Result {
        for (_, name, tid) in extern_fns {
            self.declare_extern_fn(name, *tid)?;
        }
        for (var, name, tid) in extern_consts {
            self.declare_extern_const(*var, name, *tid)?;
        }

        Ok(())
    }

    fn forward_declare_types(&mut self) -> std::fmt::Result {
        for tid in self.types {
            self.forward_declare_tid(tid)?;
        }

        Ok(())
    }

    fn declare_function_input(&mut self, tid: TypeId, input: &[TypeId]) -> std::fmt::Result {
        if input.is_empty() {
            return writeln!(self.w, "typedef void {};", Self::format_function_input(tid));
        }

        writeln!(
            self.w,
            "typedef struct {} {{",
            Self::format_function_input(tid)
        )?;
        for (idx, tid) in input.iter().enumerate() {
            writeln!(self.w, "    {} _{idx};", Self::format_tid(*tid))?;
        }
        writeln!(self.w, "}} {};", Self::format_function_input(tid))?;
        Ok(())
    }

    fn declare_function_output(&mut self, tid: TypeId, output: &StackState) -> std::fmt::Result {
        if !output.is_reachable() || output.reachable().is_empty() {
            return writeln!(
                self.w,
                "typedef void {};",
                Self::format_function_output(tid)
            );
        }

        let output = output.reachable();

        writeln!(
            self.w,
            "typedef struct {} {{",
            Self::format_function_output(tid)
        )?;
        for (idx, tid) in output.iter().enumerate() {
            writeln!(self.w, "    {} _{idx};", Self::format_tid(*tid))?;
        }
        writeln!(self.w, "}} {};", Self::format_function_output(tid))?;
        Ok(())
    }

    fn declare_tid(&mut self, tid: TypeId) -> std::fmt::Result {
        writeln!(self.w, "// {}", (*self.typestore).fmt(tid))?;

        let repr_tid = *self.representations.get(&tid).unwrap();
        if repr_tid != tid {
            writeln!(
                self.w,
                "typedef {} {};",
                Self::format_tid(repr_tid),
                Self::format_tid(tid),
            )?;

            if matches!(self.typestore.get(tid), Some(Type::Function(_))) {
                writeln!(
                    self.w,
                    "typedef {} {};",
                    Self::format_function_input(repr_tid),
                    Self::format_function_input(tid),
                )?;

                writeln!(
                    self.w,
                    "typedef {} {};",
                    Self::format_function_output(repr_tid),
                    Self::format_function_output(tid),
                )?;
            }

            return Ok(());
        }

        match self.typestore.get(tid).unwrap().clone() {
            Type::TypeVar(_) | Type::RigidTypeVar(_) => unreachable!(),
            Type::Extern(e_tid) => {
                writeln!(
                    self.w,
                    "typedef {} {};",
                    self.externs.types.get(&e_tid).unwrap(),
                    Self::format_tid(tid)
                )?;
            }
            Type::Builtin(builtin_type) => {
                let c_type = match builtin_type {
                    BuiltinType::U8 => "uint8_t",
                    BuiltinType::U64 => "uint64_t",
                    BuiltinType::Bool => "bool",
                    BuiltinType::Char => "char",
                    BuiltinType::CVarArgs => unreachable!(),
                };

                writeln!(self.w, "typedef {c_type} {};", Self::format_tid(tid))?;
            }
            Type::Function(f) => {
                self.declare_function_input(tid, &f.input)?;
                self.declare_function_output(tid, &f.output)?;

                writeln!(
                    self.w,
                    "typedef {} (*{})({});",
                    Self::format_function_output(tid),
                    Self::format_tid(tid),
                    Self::format_function_input(tid)
                )?;
            }
            Type::Pointer(p) => {
                let modifier = Self::format_mutability(p.mutability);

                writeln!(
                    self.w,
                    "typedef {modifier}{}* {};",
                    Self::format_tid(p.tid),
                    Self::format_tid(tid)
                )?;
            }
            Type::Struct(s) => {
                let sid = s.sid;
                let members = self.typestore.get_struct_members(s);

                writeln!(
                    self.w,
                    "typedef struct {} {{",
                    self.format_struct_id(sid, tid)
                )?;
                for (tag, tid) in members.iter().enumerate() {
                    writeln!(self.w, "    {} _{tag};", Self::format_tid(*tid))?;
                }
                writeln!(self.w, "}} {};", Self::format_tid(tid))?;
            }
            Type::Enum(e) => {
                let eid = e.eid;

                let variants = self.typestore.get_enum_variants(e.eid, e.args.clone());
                writeln!(
                    self.w,
                    "typedef struct {} {{",
                    self.format_enum_id(eid, tid)
                )?;
                writeln!(self.w, "    enum {{")?;
                for (tag, _) in variants.iter().enumerate() {
                    writeln!(self.w, "        {},", self.format_enum_tag(eid, tid, tag))?;
                }
                writeln!(self.w, "    }} tag;")?;
                writeln!(self.w, "    union {{")?;
                for (tag, tid) in variants.iter().enumerate() {
                    if let Some(tid) = tid {
                        writeln!(self.w, "        {} _{tag};", Self::format_tid(*tid))?;
                    }
                }
                writeln!(self.w, "    }} value;")?;
                writeln!(self.w, "}} {};", Self::format_tid(tid))?;
            }
            Type::Tuple(inner) => {
                writeln!(self.w, "typedef struct {} {{", self.format_tuple_id(tid))?;
                for (tag, tid) in inner.iter().enumerate() {
                    writeln!(self.w, "    {} _{tag};", Self::format_tid(*tid))?;
                }
                writeln!(self.w, "}} {};", Self::format_tid(tid))?;
            }
            Type::Variant(_) => {
                unreachable!("Variants should have been erased by lowering");
            }
            Type::Type(_) => {
                writeln!(
                    self.w,
                    "typedef {} {};",
                    Self::format_metatype_tid(),
                    Self::format_tid(tid)
                )?;
            }
            Type::Projection(_) => todo!(),
        }

        Ok(())
    }

    fn declare_metatypes(&mut self, metatypes: &[&TypeId]) -> std::fmt::Result {
        if metatypes.is_empty() {
            return Ok(());
        }

        writeln!(self.w, "typedef enum {{")?;
        for tid in metatypes {
            writeln!(
                self.w,
                "    {}, // {}",
                Self::format_metatype(**tid),
                (*self.typestore).fmt(**tid)
            )?;
        }
        writeln!(self.w, "}} {};", Self::format_metatype_tid())?;
        Ok(())
    }

    fn declare_types(&mut self) -> std::fmt::Result {
        let metatypes: Vec<&TypeId> = self
            .types
            .iter()
            .filter(|tid| matches!(self.typestore.get(**tid), Some(Type::Type(_))))
            .collect();
        self.declare_metatypes(&metatypes)?;
        for tid in self.types {
            self.declare_tid(*tid)?;
        }

        Ok(())
    }

    fn forward_declare_functions(&mut self) -> std::fmt::Result {
        for (var, func) in self.fns {
            let tid = self.typestore.intern(Type::Function(func.ty.clone()));
            writeln!(
                self.w,
                "static {} {}({});",
                Self::format_function_output(tid),
                Self::format_var(*var),
                Self::format_function_input(tid)
            )?;
        }

        Ok(())
    }

    fn get_stack_effect(&self, tid: TypeId) -> FunctionType {
        let Type::Function(f) = self.typestore.get(tid).cloned().unwrap() else {
            unreachable!();
        };

        f
    }

    fn generate_input_binding(
        &mut self,
        tid: TypeId,
        input: &[TypeId],
        stack: &mut Vec<(TypeId, usize)>,
    ) -> Result<Option<usize>, std::fmt::Error> {
        if input.is_empty() {
            return Ok(None);
        }

        let ident = self.next_stack_ident();
        writeln!(
            self.w,
            "    {} {} = {{",
            Self::format_function_input(tid),
            Self::format_stack_ident(ident)
        )?;
        for (idx, _) in input.iter().enumerate().rev() {
            let (_, ident) = stack.pop().unwrap();
            writeln!(
                self.w,
                "        ._{idx} = {},",
                Self::format_stack_ident(ident)
            )?;
        }
        writeln!(self.w, "    }};")?;
        Ok(Some(ident))
    }

    fn generate_output_unbinding(
        &mut self,
        output_ident: usize,
        output: &StackState,
        stack: &mut Vec<(TypeId, usize)>,
    ) -> std::fmt::Result {
        if let StackState::Reachable(output) = output {
            for (idx, tid) in output.iter().enumerate() {
                let ident = self.next_stack_ident();
                writeln!(
                    self.w,
                    "    const {} {} = {}._{idx};",
                    Self::format_tid(*tid),
                    Self::format_stack_ident(ident),
                    Self::format_stack_ident(output_ident)
                )?;
                stack.push((*tid, ident));
            }
        }
        Ok(())
    }

    fn format_extern_input(&self, tid: TypeId, ident: (TypeId, usize)) -> String {
        match self.typestore.get(tid).unwrap() {
            Type::Builtin(BuiltinType::CVarArgs) => match self.typestore.get(ident.0).unwrap() {
                Type::Tuple(tids) => {
                    if tids.is_empty() {
                        return String::new();
                    }

                    tids[1..].iter().enumerate().fold(
                        format!("{}._0", Self::format_stack_ident(ident.1)),
                        |acc, (idx, _)| {
                            format!("{acc}, {}._{}", Self::format_stack_ident(ident.1), idx + 1)
                        },
                    )
                }
                _ => Self::format_stack_ident(ident.1),
            },
            _ => Self::format_stack_ident(ident.1),
        }
    }

    fn format_extern_function_inputs(
        &self,
        input: Vec<TypeId>,
        stack: &mut Vec<(TypeId, usize)>,
    ) -> String {
        if input.is_empty() {
            return String::new();
        }

        assert!(input.len() <= stack.len());
        let idents = stack.split_off(stack.len() - input.len());

        input
            .into_iter()
            .zip(idents)
            .rev()
            .fold(String::new(), |acc, (tid, ident)| {
                if acc.is_empty() {
                    self.format_extern_input(tid, ident)
                } else {
                    format!("{}, {acc}", self.format_extern_input(tid, ident))
                }
            })
    }

    fn generate_extern_function_call(
        &mut self,
        name: &str,
        tid: TypeId,
        stack: &mut Vec<(TypeId, usize)>,
    ) -> std::fmt::Result {
        let FunctionType { input, output } = self.get_stack_effect(tid);

        match output {
            StackState::Reachable(output) => {
                assert!(output.len() == 1);

                let ident = self.next_stack_ident();
                let inputs = self.format_extern_function_inputs(input, stack);

                writeln!(
                    self.w,
                    "    {} {} = {name}({inputs});",
                    Self::format_tid(output[0]),
                    Self::format_stack_ident(ident),
                )?;

                stack.push((output[0], ident));
            }
            StackState::Unreachable => {
                let inputs = self.format_extern_function_inputs(input, stack);

                writeln!(self.w, "    {name}({inputs});",)?;
            }
        }

        Ok(())
    }

    fn generate_haystack_function_call(
        &mut self,
        tid: TypeId,
        fn_ident: String,
        stack: &mut Vec<(TypeId, usize)>,
    ) -> std::fmt::Result {
        let func = self.get_stack_effect(tid);
        let input = self.generate_input_binding(tid, &func.input, stack)?;

        let (output_prefix, output) = match &func.output {
            StackState::Unreachable => (String::new(), None),
            StackState::Reachable(output) if output.is_empty() => (String::new(), None),
            StackState::Reachable(_) => {
                let output = self.next_stack_ident();
                (
                    format!(
                        "const {} {} = ",
                        Self::format_function_output(tid),
                        Self::format_stack_ident(output)
                    ),
                    Some(output),
                )
            }
        };

        writeln!(
            self.w,
            "    {output_prefix}{}({});",
            fn_ident,
            match input {
                Some(input) => Self::format_stack_ident(input),
                None => "".into(),
            },
        )?;
        if let Some(output) = output {
            self.generate_output_unbinding(output, &func.output, stack)?;
        }
        Ok(())
    }

    fn generate_function_call(
        &mut self,
        var: &Var,
        stack: &mut Vec<(TypeId, usize)>,
    ) -> std::fmt::Result {
        if let Some((_, name, tid)) = self.externs.fns.iter().find(|(v, _, _)| v == var) {
            self.generate_extern_function_call(name, *tid, stack)
        } else {
            let tid = *self
                .type_lookup
                .get(var)
                .expect("Vars should be resolvable");
            self.generate_haystack_function_call(tid, Self::format_var(*var), stack)
        }
    }

    #[allow(clippy::too_many_arguments)]
    fn generate_match_case(
        &mut self,
        input: usize,
        outvars: &[(TypeId, usize)],
        tid: TypeId,
        case: &MatchCase<'src, (Token<'src>, TypeId)>,
        first: bool,
        mut stack: Vec<(TypeId, usize)>,
        return_info: &ReturnInfo,
    ) -> std::fmt::Result {
        let case_tid = case.expr.meta.1;
        let FunctionType {
            output: case_output,
            ..
        } = self.get_stack_effect(case_tid);
        match case.pattern {
            MatchPattern::Variant(variant_tid) => {
                let Type::Variant(variant) = self.typestore.get(variant_tid).unwrap().clone()
                else {
                    unreachable!()
                };

                writeln!(
                    self.w,
                    "    {}if ({}.tag == {}) {{",
                    if first { "" } else { "else " },
                    Self::format_stack_ident(input),
                    self.format_enum_tag(variant.eid, tid, variant.variant)
                )?;

                // The case's stack effect may also consume items below the payload,
                // so the payload comes from the concrete enum, not from the case's inputs.
                let Type::Enum(concrete) = self.typestore.get(tid).unwrap().clone() else {
                    unreachable!()
                };
                let payload = self
                    .typestore
                    .get_enum_variants(concrete.eid, concrete.args.clone())
                    .get(variant.variant)
                    .cloned()
                    .flatten();
                if let Some(payload_tid) = payload {
                    let ident = self.next_stack_ident();
                    stack.push((payload_tid, ident));

                    writeln!(
                        self.w,
                        "    const {} {} = {}.value._{};",
                        Self::format_tid(payload_tid),
                        Self::format_stack_ident(ident),
                        Self::format_stack_ident(input),
                        variant.variant
                    )?;
                }

                self.generate_expr(&case.expr, &mut stack, return_info)?;
                self.generate_back_assignment(&case_output, outvars, &mut stack)?;

                writeln!(self.w, "    }}")?;
            }
        }

        Ok(())
    }

    fn generate_match_expr(
        &mut self,
        tid: TypeId,
        match_expr: &MatchExpr<'src, (Token<'src>, TypeId)>,
        stack: &mut Vec<(TypeId, usize)>,
        return_info: &ReturnInfo,
    ) -> std::fmt::Result {
        let (_, enum_input) = stack.pop().unwrap();

        let FunctionType { input, output } = self.get_stack_effect(tid);

        // The stack effect lists inputs bottom to top, so the matched enum is the last one.
        // Cases may also consume items below the enum, so they start from the full stack.
        let enum_tid = *input.last().unwrap();
        let case_stack = stack.clone();
        for _ in 1..input.len() {
            stack.pop().unwrap();
        }

        let mut outvars = vec![];
        if let StackState::Reachable(output) = &output {
            for tid in output {
                let ident = self.next_stack_ident();
                outvars.push((*tid, ident));
                writeln!(
                    self.w,
                    "    {} {};",
                    Self::format_tid(*tid),
                    Self::format_stack_ident(ident)
                )?;
            }
        }

        let mut first = true;
        for case in &match_expr.cases {
            self.generate_match_case(
                enum_input,
                &outvars,
                enum_tid,
                case,
                first,
                case_stack.clone(),
                return_info,
            )?;
            first = false;
        }
        if let Some(finally) = &match_expr.finally {
            let mut stack = case_stack.clone();
            let FunctionType { output, .. } = self.get_stack_effect(finally.meta.1);
            writeln!(self.w, "    else {{")?;
            self.generate_expr(finally, &mut stack, return_info)?;
            self.generate_back_assignment(&output, &outvars, &mut stack)?;
            writeln!(self.w, "    }}")?;
        }

        for output in outvars {
            stack.push(output);
        }

        Ok(())
    }

    fn generate_back_assignment(
        &mut self,
        output: &StackState,
        outvars: &[(TypeId, usize)],
        stack: &mut Vec<(TypeId, usize)>,
    ) -> std::fmt::Result {
        if !output.is_reachable() {
            return Ok(());
        }

        for (_, outvar) in outvars.iter().rev() {
            let (_, ident) = stack.pop().unwrap();

            writeln!(
                self.w,
                "    {} = {};",
                Self::format_stack_ident(*outvar),
                Self::format_stack_ident(ident)
            )?;
        }

        Ok(())
    }

    fn generate_comparison_or_ordering_expr(
        &mut self,
        tid: TypeId,
        operator: &str,
        stack: &mut Vec<(TypeId, usize)>,
    ) -> std::fmt::Result {
        let FunctionType { input, output } = self.get_stack_effect(tid);
        assert!(input.len() == 2);
        assert!(output.is_reachable());
        let output = output.reachable();
        assert!(output.len() == 1);

        let ident = self.next_stack_ident();
        let right = stack.pop().unwrap();
        let left = stack.pop().unwrap();

        assert_eq!(&vec![right.0, left.0], &input);
        writeln!(
            self.w,
            "    const {} {} = {} {operator} {};",
            Self::format_tid(output[0]),
            Self::format_stack_ident(ident),
            Self::format_stack_ident(left.1),
            Self::format_stack_ident(right.1)
        )?;

        stack.push((output[0], ident));
        Ok(())
    }

    fn generate_expr(
        &mut self,
        expr: &Expr<'src, (Token<'src>, TypeId)>,
        stack: &mut Vec<(TypeId, usize)>,
        return_info: &ReturnInfo,
    ) -> std::fmt::Result {
        writeln!(self.w, "    // {}", expr.meta.0)?;
        let tid = expr.meta.1;

        match &expr.expr {
            ExprKind::U8(n) => {
                let FunctionType { input, output } = self.get_stack_effect(tid);
                assert!(input.is_empty());
                assert!(output.is_reachable());
                let output = output.reachable();
                assert!(output.len() == 1);
                let ident = self.next_stack_ident();
                stack.push((output[0], ident));

                writeln!(
                    self.w,
                    "    const {} {} = {n};",
                    Self::format_tid(output[0]),
                    Self::format_stack_ident(ident)
                )?;
            }
            ExprKind::U64(n) => {
                let FunctionType { input, output } = self.get_stack_effect(tid);
                assert!(input.is_empty());
                assert!(output.is_reachable());
                let output = output.reachable();
                assert!(output.len() == 1);
                let ident = self.next_stack_ident();
                stack.push((output[0], ident));

                writeln!(
                    self.w,
                    "    const {} {} = {n};",
                    Self::format_tid(output[0]),
                    Self::format_stack_ident(ident)
                )?;
            }
            ExprKind::Bool(b) => {
                let FunctionType { input, output } = self.get_stack_effect(tid);
                assert!(input.is_empty());
                assert!(output.is_reachable());
                let output = output.reachable();
                assert!(output.len() == 1);
                let ident = self.next_stack_ident();
                stack.push((output[0], ident));

                writeln!(
                    self.w,
                    "    const {} {} = {b};",
                    Self::format_tid(output[0]),
                    Self::format_stack_ident(ident)
                )?;
            }
            ExprKind::String(s) => {
                let ident = self.next_stack_ident();

                let FunctionType { input, output } = self.get_stack_effect(tid);
                assert!(input.is_empty());
                assert!(output.is_reachable());
                let output = output.reachable();
                assert!(output.len() == 1);

                writeln!(
                    self.w,
                    "    const {} {} = {{",
                    Self::format_tid(output[0]),
                    Self::format_stack_ident(ident)
                )?;
                writeln!(self.w, "        ._0 = \"{s}\",")?;
                writeln!(self.w, "        ._1 = sizeof(\"{s}\") - 1,")?;
                writeln!(self.w, "    }};")?;

                stack.push((output[0], ident));
            }
            ExprKind::CString(s) => {
                let ident = self.next_stack_ident();

                let FunctionType { input, output } = self.get_stack_effect(tid);
                assert!(input.is_empty());
                assert!(output.is_reachable());
                let output = output.reachable();
                assert!(output.len() == 1);

                writeln!(
                    self.w,
                    "    const {} {} = \"{s}\";",
                    Self::format_tid(output[0]),
                    Self::format_stack_ident(ident)
                )?;

                stack.push((output[0], ident));
            }
            ExprKind::Char(c) => {
                let FunctionType { input, output } = self.get_stack_effect(tid);
                assert!(input.is_empty());
                assert!(output.is_reachable());
                let output = output.reachable();
                assert!(output.len() == 1);
                let ident = self.next_stack_ident();
                stack.push((output[0], ident));

                writeln!(
                    self.w,
                    "    const {} {} = '{c}';",
                    Self::format_tid(output[0]),
                    Self::format_stack_ident(ident)
                )?;
            }
            ExprKind::Place(place) => {
                let ident = self.next_stack_ident();
                stack.push((tid, ident));
                writeln!(
                    self.w,
                    "    const {} {} = {};",
                    Self::format_tid(tid),
                    Self::format_stack_ident(ident),
                    Self::format_place(place)
                )?;
            }
            ExprKind::Invoke(place) => {
                self.generate_function_call(&place.base, stack)?;
            }
            ExprKind::Projection(proj) => {
                let FunctionType { input, output } = self.get_stack_effect(tid);

                assert!(input.len() == 1);
                assert!(output.is_reachable());
                let output = output.reachable();
                assert!(output.len() == 1);

                let (_, base) = stack.pop().unwrap();
                let ident = self.next_stack_ident();

                stack.push((output[0], ident));

                writeln!(
                    self.w,
                    "    const {} {} = {}{};",
                    Self::format_tid(output[0]),
                    Self::format_stack_ident(ident),
                    Self::format_stack_ident(base),
                    Self::format_projections(proj)
                )?;
            }
            ExprKind::Ref { place, .. } => {
                let ident = self.next_stack_ident();
                writeln!(
                    self.w,
                    "    {} {} = &{};",
                    Self::format_tid(tid),
                    Self::format_stack_ident(ident),
                    Self::format_place(place)
                )?;

                stack.push((tid, ident));
            }
            ExprKind::Block(exprs) => {
                let FunctionType { output, .. } = self.get_stack_effect(tid);

                let mut idents = vec![];
                if let StackState::Reachable(output) = &output {
                    for tid in output {
                        let ident = self.next_stack_ident();
                        idents.push((*tid, ident));
                        writeln!(
                            self.w,
                            "    {} {};",
                            Self::format_tid(*tid),
                            Self::format_stack_ident(ident)
                        )?;
                    }
                }

                writeln!(self.w, "    {{")?;
                for expr in exprs {
                    self.generate_expr(expr, stack, return_info)?;
                }

                for (_, outvar) in idents.iter().rev() {
                    let (_, invar) = stack.pop().unwrap();
                    writeln!(
                        self.w,
                        "    {} = {};",
                        Self::format_stack_ident(*outvar),
                        Self::format_stack_ident(invar)
                    )?;
                }

                stack.extend(idents);

                writeln!(self.w, "    }}")?;
            }
            ExprKind::Tuple(exprs) => {
                let FunctionType { input, output } = self.get_stack_effect(tid);

                assert!(input.is_empty());

                let output_info = match output {
                    StackState::Reachable(output) => {
                        assert!(output.len() == 1);
                        let output_ident = self.next_stack_ident();
                        writeln!(
                            self.w,
                            "    {} {};",
                            Self::format_tid(output[0]),
                            Self::format_stack_ident(output_ident)
                        )?;

                        Some((output[0], output_ident))
                    }
                    StackState::Unreachable => None,
                };

                writeln!(self.w, "    {{")?;
                let mut fresh_stack = vec![];
                for expr in exprs {
                    self.generate_expr(expr, &mut fresh_stack, return_info)?;
                }

                if let Some((tid, ident)) = output_info {
                    writeln!(
                        self.w,
                        "    {} = ({}){{",
                        Self::format_stack_ident(ident),
                        Self::format_tid(tid),
                    )?;
                    for (_, ident) in fresh_stack {
                        writeln!(self.w, "        {},", Self::format_stack_ident(ident))?;
                    }
                    writeln!(self.w, "    }};")?;
                    stack.push((tid, ident));
                }

                writeln!(self.w, "    }}")?;
            }
            ExprKind::Bind(vars) => {
                let FunctionType { input, output } = self.get_stack_effect(tid);
                assert!(input.len() == vars.len());
                assert!(output.is_reachable());
                let output = output.reachable();
                assert!(output.is_empty());
                assert!(vars.len() <= stack.len());

                for (tid, var) in input.into_iter().zip(vars.iter()).rev() {
                    let (_, ident) = stack.pop().unwrap();
                    writeln!(
                        self.w,
                        "    {} {} = {};",
                        Self::format_tid(tid),
                        Self::format_var(*var),
                        Self::format_stack_ident(ident)
                    )?;

                    self.type_lookup.insert(*var, tid);
                }
            }
            ExprKind::Call => {
                let FunctionType { input, .. } = self.get_stack_effect(tid);
                assert!(!input.is_empty());

                let (tid, ident) = stack.pop().unwrap();
                self.generate_haystack_function_call(tid, Self::format_stack_ident(ident), stack)?;
            }
            ExprKind::Type(_) => {
                let FunctionType { input, output } = self.get_stack_effect(tid);
                assert!(input.is_empty());
                assert!(output.is_reachable());
                let output = output.reachable();
                assert!(output.len() == 1);
                let ident = self.next_stack_ident();
                // TODO: metatypes can't be handled quite like normal tids.
                stack.push((output[0], ident));
                writeln!(
                    self.w,
                    "    const {} {} = {};",
                    Self::format_metatype_tid(),
                    Self::format_stack_ident(ident),
                    Self::format_metatype(output[0]),
                )?
            }
            ExprKind::UncheckedCast => {
                let FunctionType { input, output } = self.get_stack_effect(tid);
                assert!(input.len() == 2);
                assert!(output.is_reachable());
                let output = output.reachable();
                assert!(output.len() == 1);

                let Type::Type(inner) = self.typestore.get(input[1]).unwrap() else {
                    todo!()
                };
                let inner = *inner;

                stack.pop().unwrap();
                let (_, from) = stack.pop().unwrap();

                let into = self.next_stack_ident();
                stack.push((output[0], into));

                writeln!(
                    self.w,
                    "    {} {} = ({}){};",
                    Self::format_tid(output[0]),
                    Self::format_stack_ident(into),
                    Self::format_tid(inner),
                    Self::format_stack_ident(from),
                )?;
            }
            ExprKind::Add(_) => {
                let FunctionType { input, output } = self.get_stack_effect(tid);
                assert!(input.len() == 2);
                assert!(output.is_reachable());
                let output = output.reachable();
                assert!(output.len() == 1);

                let ident = self.next_stack_ident();
                let right = stack.pop().unwrap();
                let left = stack.pop().unwrap();

                writeln!(
                    self.w,
                    "    const {} {} = {} + {};",
                    Self::format_tid(output[0]),
                    Self::format_stack_ident(ident),
                    Self::format_stack_ident(left.1),
                    Self::format_stack_ident(right.1)
                )?;

                stack.push((output[0], ident));
            }
            ExprKind::Sub(_) => {
                let FunctionType { input, output } = self.get_stack_effect(tid);
                assert!(input.len() == 2);
                assert!(output.is_reachable());
                let output = output.reachable();
                assert!(output.len() == 1);

                let ident = self.next_stack_ident();
                let right = stack.pop().unwrap();
                let left = stack.pop().unwrap();

                assert_eq!(&vec![right.0, left.0], &input);
                writeln!(
                    self.w,
                    "    const {} {} = {} - {};",
                    Self::format_tid(output[0]),
                    Self::format_stack_ident(ident),
                    Self::format_stack_ident(left.1),
                    Self::format_stack_ident(right.1)
                )?;

                stack.push((output[0], ident));
            }
            ExprKind::Mul(_) => {
                let FunctionType { input, output } = self.get_stack_effect(tid);
                assert!(input.len() == 2);
                assert!(output.is_reachable());
                let output = output.reachable();
                assert!(output.len() == 1);

                let ident = self.next_stack_ident();
                let right = stack.pop().unwrap();
                let left = stack.pop().unwrap();

                assert_eq!(&vec![right.0, left.0], &input);
                writeln!(
                    self.w,
                    "    const {} {} = {} * {};",
                    Self::format_tid(output[0]),
                    Self::format_stack_ident(ident),
                    Self::format_stack_ident(left.1),
                    Self::format_stack_ident(right.1)
                )?;

                stack.push((output[0], ident));
            }
            ExprKind::UntypedEq => self.generate_comparison_or_ordering_expr(tid, "==", stack)?,
            ExprKind::UntypedNe => self.generate_comparison_or_ordering_expr(tid, "!=", stack)?,
            ExprKind::UntypedLt => self.generate_comparison_or_ordering_expr(tid, "<", stack)?,
            ExprKind::UntypedLe => self.generate_comparison_or_ordering_expr(tid, "<=", stack)?,
            ExprKind::UntypedGt => self.generate_comparison_or_ordering_expr(tid, ">", stack)?,
            ExprKind::UntypedGe => self.generate_comparison_or_ordering_expr(tid, ">=", stack)?,
            ExprKind::Pack => {
                let FunctionType { mut input, output } = self.get_stack_effect(tid);
                assert!(output.is_reachable());
                let output = output.reachable();
                assert!(output.len() == 1);

                // discard the metatype
                stack.pop();
                input.pop();

                match self.typestore.get(output[0]).unwrap().clone() {
                    Type::Variant(variant) => {
                        assert!(input.len() <= 1);

                        let input_tid = input.pop();
                        let ident = self.next_stack_ident();
                        writeln!(
                            self.w,
                            "    const {} {} = {{",
                            Self::format_tid(output[0]),
                            Self::format_stack_ident(ident)
                        )?;
                        writeln!(
                            self.w,
                            "        .tag = {},",
                            self.format_enum_tag(variant.eid, output[0], variant.variant)
                        )?;
                        if input_tid.is_some() {
                            let (_, input_ident) = stack.pop().unwrap();
                            writeln!(
                                self.w,
                                "        .value._{} = {},",
                                variant.variant,
                                Self::format_stack_ident(input_ident)
                            )?;
                        }
                        writeln!(self.w, "    }};")?;

                        stack.push((output[0], ident));
                    }
                    Type::Struct(_) | Type::Tuple(_) => {
                        let ident = self.next_stack_ident();
                        writeln!(
                            self.w,
                            "    const {} {} = {{",
                            Self::format_tid(output[0]),
                            Self::format_stack_ident(ident)
                        )?;

                        for (idx, _) in input.iter().enumerate().rev() {
                            let (_, ident) = stack.pop().unwrap();
                            writeln!(
                                self.w,
                                "        ._{idx} = {},",
                                Self::format_stack_ident(ident)
                            )?;
                        }
                        writeln!(self.w, "}};")?;

                        stack.push((output[0], ident))
                    }
                    _ => unreachable!(),
                };
            }
            ExprKind::Unpack => {
                let FunctionType { input, output } = self.get_stack_effect(tid);

                assert!(input.len() == 1);
                assert!(output.is_reachable());
                let output = output.reachable();
                let (_, parent) = stack.pop().unwrap();
                for (idx, tid) in output.iter().enumerate() {
                    let ident = self.next_stack_ident();
                    stack.push((*tid, ident));
                    writeln!(
                        self.w,
                        "    const {} {} = {}._{idx};",
                        Self::format_tid(*tid),
                        Self::format_stack_ident(ident),
                        Self::format_stack_ident(parent)
                    )?;
                }
            }
            ExprKind::SizeOf => {
                let FunctionType { input, output } = self.get_stack_effect(tid);
                assert!(input.len() == 1);
                assert!(output.is_reachable());
                let output = output.reachable();
                assert!(output.len() == 1);

                let (ty_tid, _) = stack.pop().unwrap();
                let Type::Type(inner_tid) = self.typestore.get(ty_tid).unwrap() else {
                    todo!("{}", (*self.typestore).fmt(ty_tid));
                };
                let inner_tid = *inner_tid;

                let ident = self.next_stack_ident();
                stack.push((output[0], ident));

                writeln!(
                    self.w,
                    "    const {} {} = sizeof({});",
                    Self::format_tid(output[0]),
                    Self::format_stack_ident(ident),
                    Self::format_tid(inner_tid),
                )?;
            }
            ExprKind::Match(match_expr) => {
                self.generate_match_expr(tid, match_expr, stack, return_info)?
            }
            ExprKind::While { condition, body } => {
                let mut fresh_stack = vec![];
                for (tid, ident) in stack.iter() {
                    let fresh_ident = self.next_stack_ident();
                    writeln!(
                        self.w,
                        "    {} {} = {};",
                        Self::format_tid(*tid),
                        Self::format_stack_ident(fresh_ident),
                        Self::format_stack_ident(*ident)
                    )?;
                    fresh_stack.push((*tid, fresh_ident));
                }

                *stack = fresh_stack.clone();

                writeln!(self.w, "    while (1) {{")?;
                for expr in condition {
                    self.generate_expr(expr, stack, return_info)?;
                }

                let (_, ident) = stack.pop().unwrap();

                writeln!(self.w, "    if (!{}) {{", Self::format_stack_ident(ident))?;

                assert!(stack.len() == fresh_stack.len());

                for ((_, ident), (_, value)) in fresh_stack.iter().zip(stack.iter()) {
                    writeln!(
                        self.w,
                        "        {} = {};",
                        Self::format_stack_ident(*ident),
                        Self::format_stack_ident(*value)
                    )?;
                }

                writeln!(self.w, "        break;")?;
                writeln!(self.w, "    }}")?;
                self.generate_expr(body, stack, return_info)?;

                let FunctionType {
                    output: body_output,
                    ..
                } = self.get_stack_effect(body.meta.1);
                self.generate_back_assignment(&body_output, &fresh_stack, stack)?;

                writeln!(self.w, "}}")?;

                *stack = fresh_stack;
            }
            ExprKind::If(if_expr) => {
                let FunctionType { input, output } = self.get_stack_effect(tid);

                assert!(!input.is_empty());

                let mut outvars = vec![];
                if let StackState::Reachable(output) = &output {
                    for tid in output {
                        let ident = self.next_stack_ident();
                        writeln!(
                            self.w,
                            "    {} {};",
                            Self::format_tid(*tid),
                            Self::format_stack_ident(ident)
                        )?;
                        outvars.push((*tid, ident))
                    }
                }
                let (_, condition) = stack.pop().unwrap();
                writeln!(
                    self.w,
                    "    if ({}) {{",
                    Self::format_stack_ident(condition)
                )?;
                let mut then_stack = stack.clone();
                self.generate_expr(&if_expr.then, &mut then_stack, return_info)?;

                let FunctionType {
                    output: then_output,
                    ..
                } = self.get_stack_effect(if_expr.then.meta.1);
                self.generate_back_assignment(&then_output, &outvars, &mut then_stack)?;

                writeln!(self.w, "    }} else {{")?;

                let mut otherwise_stack = stack.clone();
                self.generate_expr(&if_expr.otherwise, &mut otherwise_stack, return_info)?;
                let FunctionType {
                    output: otherwise_output,
                    ..
                } = self.get_stack_effect(if_expr.otherwise.meta.1);
                self.generate_back_assignment(&otherwise_output, &outvars, &mut otherwise_stack)?;

                writeln!(self.w, "    }}")?;

                for _ in &input[1..] {
                    stack.pop().unwrap();
                }

                stack.extend(outvars)
            }
            ExprKind::Read => {
                let FunctionType { input, output } = self.get_stack_effect(tid);
                assert!(input.len() == 1);
                assert!(output.is_reachable());
                let output = output.reachable();
                assert!(output.len() == 1);
                let (_, ptr) = stack.pop().unwrap();

                let ident = self.next_stack_ident();
                stack.push((output[0], ident));

                writeln!(
                    self.w,
                    "    const {} {} = *{};",
                    Self::format_tid(output[0]),
                    Self::format_stack_ident(ident),
                    Self::format_stack_ident(ptr)
                )?;
            }
            ExprKind::Write => {
                let FunctionType { input, output } = self.get_stack_effect(tid);
                assert!(input.len() == 2);
                assert!(output.is_reachable());
                let output = output.reachable();
                assert!(output.is_empty());

                let (_, ptr) = stack.pop().unwrap();
                let (_, val) = stack.pop().unwrap();

                writeln!(
                    self.w,
                    "    *{} = {};",
                    Self::format_stack_ident(ptr),
                    Self::format_stack_ident(val)
                )?;
            }
            ExprKind::Return => {
                self.generate_return(return_info, stack)?;
            }
        }

        Ok(())
    }

    fn next_stack_ident(&mut self) -> usize {
        let ident = self.ident_count;
        self.ident_count += 1;
        ident
    }

    fn generate_input_unbinding(
        &mut self,
        input: &[TypeId],
    ) -> Result<Vec<(TypeId, usize)>, std::fmt::Error> {
        let mut stack = vec![];
        for (idx, tid) in input.iter().enumerate() {
            let stack_ident = self.next_stack_ident();
            writeln!(
                self.w,
                "    const {} {} = input._{idx};",
                Self::format_tid(*tid),
                Self::format_stack_ident(stack_ident)
            )?;
            stack.push((*tid, stack_ident))
        }

        Ok(stack)
    }

    fn generate_return(
        &mut self,
        return_info: &ReturnInfo,
        stack: &mut [(TypeId, usize)],
    ) -> std::fmt::Result {
        if !return_info.output.is_reachable() {
            return Ok(());
        }

        let output = return_info.output.reachable();

        if output.is_empty() {
            return Ok(());
        }

        assert!(
            output.len() == stack.len(),
            "{} vs {:?}",
            self.typestore.fmt_many(output),
            stack
        );
        writeln!(
            self.w,
            "    const {} output = {{",
            Self::format_function_output(return_info.tid)
        )?;
        for (idx, (_, ident)) in stack.iter().enumerate() {
            writeln!(
                self.w,
                "        ._{idx} = {},",
                Self::format_stack_ident(*ident)
            )?;
        }
        writeln!(self.w, "    }};")?;

        writeln!(self.w, "    return output;")?;

        Ok(())
    }

    fn declare_function(&mut self, var: &Var, func: &TypedFunction<'src>) -> std::fmt::Result {
        let tid = self.typestore.intern(Type::Function(func.ty.clone()));
        let return_info = ReturnInfo {
            tid,
            output: func.ty.output.clone(),
        };

        writeln!(
            self.w,
            "static {} {}({}{}) {{",
            Self::format_function_output(tid),
            Self::format_var(*var),
            Self::format_function_input(tid),
            match func.ty.input.len() {
                0 => "",
                _ => " input",
            }
        )?;
        let mut stack = self.generate_input_unbinding(&func.ty.input)?;
        self.generate_expr(&func.expr, &mut stack, &return_info)?;

        let Type::Function(FunctionType { output, .. }) =
            self.typestore.get(func.expr.meta.1).cloned().unwrap()
        else {
            unreachable!();
        };
        let return_info = ReturnInfo { tid, output };
        self.generate_return(&return_info, &mut stack)?;
        writeln!(self.w, "}}")?;

        Ok(())
    }

    fn declare_functions(&mut self) -> std::fmt::Result {
        for (var, func) in self.fns {
            self.declare_function(var, func)?;
        }

        Ok(())
    }

    fn type_dependencies(
        typestore: &mut TypeStore<Token<'_>>,
        tid: TypeId,
        representations: &mut HashMap<TypeId, TypeId>,
    ) -> Vec<TypeId> {
        let repr_tid = *representations
            .entry(tid)
            .or_insert_with(|| typestore.representation_tid(tid));

        if repr_tid != tid {
            return vec![repr_tid];
        }

        match typestore.get(tid).unwrap() {
            Type::TypeVar(_) | Type::RigidTypeVar(_) => unreachable!(),
            Type::Builtin(_) | Type::Extern(_) => vec![],
            Type::Function(f) => {
                let f = f.clone();
                let mut dependencies = vec![];
                dependencies.extend(f.input);
                match f.output {
                    StackState::Reachable(output) => dependencies.extend(output),
                    StackState::Unreachable => (),
                };

                dependencies
            }
            Type::Pointer(p) => {
                vec![p.tid]
            }
            Type::Struct(s) => typestore.get_struct_members(s.clone()),
            Type::Enum(e) => typestore
                .get_enum_variants(e.eid, e.args.clone())
                .into_iter()
                .flatten()
                .collect(),
            Type::Tuple(tids) => tids.clone(),
            Type::Variant(_) => {
                unreachable!("Variants should have been lowered away")
            }
            Type::Type(tid) => vec![*tid],
            Type::Projection(_) => {
                todo!()
            }
        }
    }

    fn visit_tid(
        typestore: &mut TypeStore<Token<'_>>,
        result: &mut Vec<TypeId>,
        stack: &mut Vec<TypeId>,
        state: &mut HashMap<TypeId, VisitState>,
        tid: TypeId,
        representations: &mut HashMap<TypeId, TypeId>,
    ) -> Result<(), ()> {
        if let Some(s) = state.get(&tid) {
            match s {
                VisitState::Visited => return Ok(()),
                VisitState::Visiting => {
                    // cycle detected
                    let e = ();
                    return Err(e);
                }
            }
        };

        state.insert(tid, VisitState::Visiting);
        stack.push(tid);

        for dep in Self::type_dependencies(typestore, tid, representations) {
            Self::visit_tid(typestore, result, stack, state, dep, representations)?;
        }

        stack.pop();
        state.insert(tid, VisitState::Visited);

        result.push(tid);

        Ok(())
    }

    fn order_types(
        typestore: &mut TypeStore<Token<'_>>,
        types: &[TypeId],
        representations: &mut HashMap<TypeId, TypeId>,
    ) -> Vec<TypeId> {
        let mut result = vec![];

        let mut stack = vec![];
        let mut visited = HashMap::new();
        for tid in types {
            Self::visit_tid(
                typestore,
                &mut result,
                &mut stack,
                &mut visited,
                *tid,
                representations,
            )
            .unwrap();
        }

        result
    }

    pub fn generate_entry(&mut self, var: Var) -> std::fmt::Result {
        let argc = self.next_stack_ident();
        let argv = self.next_stack_ident();

        let mut stack = vec![];

        writeln!(
            self.w,
            "int main(int {}, const char** {}) {{",
            Self::format_stack_ident(argc),
            Self::format_stack_ident(argv)
        )?;

        let u64_tid = self.typestore.intern(Type::u64());
        let char_tid = self.typestore.intern(Type::char());
        let char_ptr_tid = self.typestore.pointer(char_tid, Mutability::Const);
        let char_ptr_ptr_tid = self.typestore.pointer(char_ptr_tid, Mutability::Const);
        stack.push((u64_tid, argc));
        stack.push((char_ptr_ptr_tid, argv));

        self.generate_function_call(&var, &mut stack)?;
        writeln!(self.w, "}}")
    }

    pub fn generate(
        w: &'a mut W,
        typestore: &'a mut TypeStore<Token<'src>>,
        externs: &'a ProgramExternInfo<'src>,
        mut world: LoweredWorld<'src>,
    ) -> std::fmt::Result {
        let types = Self::order_types(typestore, &world.world.types, &mut world.representations);

        let mut type_lookup = HashMap::new();

        world.world.functions.iter().for_each(|(var, func)| {
            let tid = typestore.intern(Type::Function(func.ty.clone()));
            assert!(type_lookup.insert(*var, tid).is_none());
        });

        externs
            .fns
            .iter()
            .for_each(|(var, _, tid)| assert!(type_lookup.insert(*var, *tid).is_none()));

        let mut gen = CCodeGen {
            typestore,
            types: &types,
            fns: &world.world.functions,
            externs,
            w,
            ident_count: 0,
            type_lookup,
            representations: &world.representations,
        };

        writeln!(&mut gen.w, "#include <stdint.h>")?;
        writeln!(&mut gen.w, "#include <stdbool.h>")?;
        gen.generate_extern_includes(&externs.includes)?;
        gen.declare_externs(&externs.fns, &externs.consts)?;
        gen.forward_declare_types()?;
        writeln!(&mut gen.w)?;
        gen.declare_types()?;
        writeln!(&mut gen.w)?;
        gen.forward_declare_functions()?;
        writeln!(&mut gen.w)?;
        gen.declare_functions()?;
        writeln!(&mut gen.w)?;
        gen.generate_entry(world.world.entry.0)?;

        Ok(())
    }
}

enum VisitState {
    Visiting,
    Visited,
}
