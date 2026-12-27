use std::borrow::Borrow;

use std::fmt::{Debug, Display, Formatter};

use lazy_static::lazy_static;
use linked_hash_map::LinkedHashMap;
use linked_hash_set::LinkedHashSet;
use rasm_parser::parser::ast::{ASTExpression, ASTStatement, ASTType};
use rasm_utils::{OptionDisplay, SliceDisplay, debug_i};
use regex::Regex;

use crate::codegen::EnhValKind;
use crate::codegen::code_manipulator::CodeManipulator;
use crate::codegen::enh_ast::{
    EnhASTFunctionDef, EnhASTIndex, EnhASTNameSpace, EnhASTType, EnhBuiltinTypeKind,
};
use crate::codegen::enh_val_context::EnhValContext;
use crate::codegen::statics::Statics;
use crate::codegen::typedef_provider::TypeDefProvider;
use crate::enh_type_check::enh_resolved_generic_types::EnhResolvedGenericTypes;
use crate::enh_type_check::typed_ast::{
    ASTTypedFunctionBody, ASTTypedFunctionDef, ASTTypedType, BuiltinTypedTypeKind,
    DefaultFunctionCall,
};
use crate::type_check::substitute;
use rasm_parser::lexer::Lexer;
use rasm_parser::lexer::tokens::Token;
use rasm_parser::parser::type_parser::TypeParser;
use rasm_parser::parser::{Parser, ParserTrait};

use super::asm::code_gen_asm::CodeGenAsm;
use super::enh_ast::EnhModuleId;

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum MacroParamKind {
    Plain,
    Type,
    StringLiteral,
    Expression,
    Expressions,
}

#[derive(Debug, Clone)]
pub enum MacroParam {
    Plain(String),
    Expression(MacroExpression),
    StringLiteral(String),
    Type(String, Option<EnhASTType>, Option<ASTTypedType>),
}

#[derive(Debug, Clone)]
pub enum MacroExpression {
    Plain(String, Option<EnhASTType>, Option<ASTTypedType>),
    StringLiteral(String),
    IntLiteral(i64),
    FloatLiteral(f64),
    Ref(String, Option<EnhASTType>, Option<ASTTypedType>),
}

impl Display for MacroExpression {
    fn fmt(&self, f: &mut Formatter<'_>) -> std::fmt::Result {
        match self {
            MacroExpression::Plain(value, _enh_asttype, _asttyped_type) => {
                f.write_str(&format!("Plain({})", value))
            }
            MacroExpression::StringLiteral(value) => {
                f.write_str(format!("StringLiteral(\"{value}\")").as_str())
            }
            MacroExpression::IntLiteral(value) => f.write_str(&format!("IntLiteral({})", value)),
            MacroExpression::FloatLiteral(value) => {
                f.write_str(&format!("FloatLiteral({})", value))
            }
            MacroExpression::Ref(value, enh_type, typed_type) => f.write_str(&format!(
                "Ref({}, {}, {})",
                value,
                OptionDisplay(enh_type),
                OptionDisplay(typed_type)
            )),
        }
    }
}

impl MacroExpression {
    pub fn render(&self) -> String {
        match self {
            MacroExpression::Plain(value, _enh_asttype, _asttyped_type) => value.clone(),
            MacroExpression::StringLiteral(value) => format!("\"{value}\""),
            MacroExpression::IntLiteral(value) => value.to_string(),
            MacroExpression::FloatLiteral(value) => value.to_string(),
            MacroExpression::Ref(value, _enh_asttype, _asttyped_type) => value.clone(),
        }
    }
}

impl Display for MacroParam {
    fn fmt(&self, f: &mut Formatter<'_>) -> std::fmt::Result {
        match self {
            MacroParam::Plain(value) => f.write_str(&format!("Plain({})", value)),
            MacroParam::Expression(macro_expression) => {
                f.write_str(&format!("Expression({macro_expression})"))
            }
            MacroParam::Type(name, enh_type, typed_type) => f.write_str(&format!(
                "Type({name}, {}, {})",
                OptionDisplay(enh_type),
                OptionDisplay(typed_type)
            )),
            MacroParam::StringLiteral(name) => {
                f.write_str(format!("StringLiteral(\"{name}\")").as_str())
            }
        }
    }
}

impl MacroParam {
    pub fn render(&self) -> String {
        match self {
            MacroParam::Plain(value) => value.clone(),
            MacroParam::Expression(macro_expression) => macro_expression.render(),
            MacroParam::Type(name, _enh_asttype, _asttyped_type) => name.clone(),
            MacroParam::StringLiteral(name) => format!("\"{name}\""),
        }
    }
}

#[derive(Debug, Clone)]
pub struct TextMacro {
    pub name: String,
    pub parameters: Vec<MacroParam>,
    pub index: EnhASTIndex,
}

impl Display for TextMacro {
    fn fmt(&self, f: &mut Formatter<'_>) -> std::fmt::Result {
        f.write_str(&format!("${}(", self.name))?;
        let parameters = self
            .parameters
            .iter()
            .map(|it| format!("{it}"))
            .collect::<Vec<String>>();
        f.write_str(&parameters.join(", "))?;
        f.write_str(")")
    }
}

impl TextMacro {
    pub fn render(&self) -> String {
        let parameters = self
            .parameters
            .iter()
            .map(|it| it.render())
            .collect::<Vec<String>>()
            .join(", ");
        format!("${}({parameters})", self.name)
    }

    pub fn get_expression(
        &self,
        i: usize,
    ) -> Result<(String, Option<EnhASTType>, Option<ASTTypedType>), String> {
        match &self.parameters[i] {
            MacroParam::Expression(macro_expression) => match macro_expression {
                MacroExpression::Plain(name, enh_asttype, asttyped_type) => {
                    Ok((name.clone(), enh_asttype.clone(), asttyped_type.clone()))
                }
                MacroExpression::StringLiteral(value) => Ok((
                    format!("\"{value}\""),
                    Some(EnhASTType::Builtin(EnhBuiltinTypeKind::String)),
                    Some(ASTTypedType::Builtin(BuiltinTypedTypeKind::String)),
                )),
                MacroExpression::IntLiteral(value) => Ok((
                    value.to_string(),
                    Some(EnhASTType::Builtin(EnhBuiltinTypeKind::Integer)),
                    Some(ASTTypedType::Builtin(BuiltinTypedTypeKind::Integer)),
                )),
                MacroExpression::FloatLiteral(value) => Ok((
                    value.to_string(),
                    Some(EnhASTType::Builtin(EnhBuiltinTypeKind::Float)),
                    Some(ASTTypedType::Builtin(BuiltinTypedTypeKind::Float)),
                )),
                MacroExpression::Ref(name, enh_asttype, asttyped_type) => {
                    Ok((name.clone(), enh_asttype.clone(), asttyped_type.clone()))
                }
            },
            it => Err(format!("Not an expression: {}", it)),
        }
    }

    pub fn get_type(
        &self,
        i: usize,
    ) -> Result<(String, Option<EnhASTType>, Option<ASTTypedType>), String> {
        match self.parameters.get(i) {
            Some(MacroParam::Type(name, enh_asttype, asttyped_type)) => {
                Ok((name.clone(), enh_asttype.clone(), asttyped_type.clone()))
            }
            Some(it) => Err(format!("Expected a type, got {it} : {}", self.index)),
            None => Err(format!(
                "Cannot get parameter {i} in macro {self}: {}",
                self.index
            )),
        }
    }

    pub fn get_plain(&self, i: usize) -> Result<String, String> {
        match self.parameters.get(i) {
            Some(MacroParam::Plain(name)) => Ok(name.clone()),
            Some(it) => Err(format!(
                "Expected a plain argument, got {it} : {}",
                self.index
            )),
            None => Err(format!(
                "Cannot get parameter {i} in macro {self}: {}",
                self.index
            )),
        }
    }
}

lazy_static! {
    static ref RE: Regex = Regex::new(r#"\$([A-Za-z]*)\(((?:[^\")]*|".*?")*)\)"#).unwrap();
}

pub struct TextMacroEvaluator {
    evaluators: LinkedHashMap<String, Box<dyn TextMacroEval>>,
    code_manipulator: Box<dyn CodeManipulator>,
}

impl TextMacroEvaluator {
    pub fn new(code_manipulator: impl CodeManipulator + 'static) -> Self {
        Self {
            evaluators: LinkedHashMap::new(),
            code_manipulator: Box::new(code_manipulator),
        }
    }

    pub fn add(&mut self, key: &str, eval: impl TextMacroEval + 'static) {
        self.evaluators.insert(key.to_owned(), Box::new(eval));
    }

    pub fn translate(
        &self,
        statics: &mut Statics,
        typed_function_def: Option<&ASTTypedFunctionDef>,
        function_def: Option<&EnhASTFunctionDef>,
        body: &str,
        pre_macro: bool,
        type_def_provider: &dyn TypeDefProvider,
    ) -> Result<String, String> {
        let index = typed_function_def
            .map(|tfd| tfd.index.clone())
            .or_else(|| function_def.map(|fd| fd.index.clone()))
            .unwrap_or(EnhASTIndex::none());

        let mut result = Vec::new();

        let lines = body.lines();

        for (i, s) in lines.enumerate() {
            let stripped_comments = self
                .code_manipulator
                .remove_comments_from_line(s.to_string());
            let matches = RE.captures_iter(&stripped_comments);

            let mut line_result = s.to_string();

            for cap in matches {
                let whole = cap.get(0).unwrap().as_str();
                let name = cap.get(1).unwrap().as_str();
                let parameters = cap.get(2).unwrap().as_str();

                let evaluator = self
                    .evaluators
                    .get(name)
                    .unwrap_or_else(|| panic!("{} macro not found", name));

                let kinds = evaluator.get_parameters();

                let parameters = self
                    .parse_params(
                        parameters,
                        typed_function_def,
                        function_def,
                        type_def_provider,
                        &kinds,
                    )
                    .map_err(|e| format!("{}: {}", e, whole))?;

                let text_macro = TextMacro {
                    index: index.mv_down(i),
                    name: name.into(),
                    parameters,
                };

                if let Some(s) = self.eval_macro(
                    statics,
                    &text_macro,
                    typed_function_def,
                    pre_macro,
                    type_def_provider,
                    function_def,
                )? {
                    line_result = line_result.replace(whole, &s);
                }
            }

            result.push(line_result);
        }

        let mut new_body = result.join("\n");

        if body.ends_with('\n') {
            new_body.push('\n');
        }

        Ok(new_body)
    }

    /// Returns the name of the functions called in the code via $call macro
    ///
    /// # Arguments
    ///
    /// * `body`: the code to scan for function calls
    ///
    /// returns: Vec<String>
    pub fn called_functions(
        &self,
        typed_function_def: Option<&ASTTypedFunctionDef>,
        function_def: Option<&EnhASTFunctionDef>,
        body: &str,
        context: &EnhValContext,
        type_def_provider: &dyn TypeDefProvider,
    ) -> Result<Vec<(TextMacro, DefaultFunctionCall)>, String> {
        let mut result = Vec::new();

        for (m, i) in self.get_macros_filter(
            typed_function_def,
            function_def,
            body,
            type_def_provider,
            &|name, _parameter| name == "call",
        )? {
            // let found_debug = format!("{m}").contains("Some") && format!("{m}").contains("error");
            // if found_debug {
            //     println!(
            //         "found Some error {} {}",
            //         OptionDisplay(&typed_function_def),
            //         OptionDisplay(&function_def)
            //     );
            //     println!(" for macro {m}");
            // }
            debug_i!("found call macro {m}");
            let types: Vec<EnhASTType> = m
                .parameters
                .iter()
                .skip(1)
                .map(|it| {
                    let ast_type = match it {
                        MacroParam::Expression(MacroExpression::Plain(_, _, Some(typed_type))) => {
                            type_def_provider
                                .get_type_from_typed_type(typed_type)
                                .ok_or_else(|| format!("Cannot find type {typed_type}"))?
                        }
                        MacroParam::Expression(MacroExpression::Plain(
                            _,
                            Some(enh_ast_type),
                            _,
                        )) => enh_ast_type.clone(),
                        MacroParam::Expression(MacroExpression::Plain(_, _, _)) => {
                            EnhASTType::Builtin(EnhBuiltinTypeKind::Integer)
                        }
                        MacroParam::StringLiteral(_) => {
                            EnhASTType::Builtin(EnhBuiltinTypeKind::String)
                        }
                        MacroParam::Expression(MacroExpression::Ref(name, None, _)) => {
                            debug_i!("found ref {name}");
                            match context.get(name.strip_prefix('$').unwrap()).unwrap() {
                                EnhValKind::ParameterRef(_, par) => par.ast_type.clone(),
                                EnhValKind::LetRef(_, ast_type, _) => ast_type.clone(),
                            }
                        }
                        MacroParam::Expression(MacroExpression::Ref(name, Some(ast_type), _)) => {
                            debug_i!("found ref {name} : {ast_type}");
                            ast_type.clone()
                        }
                        MacroParam::Plain(_) => {
                            return Err("Expected expression, found string".to_owned());
                        }
                        MacroParam::Type(_, _, _) => {
                            return Err(format!("Expected expression, found type"));
                        }
                        MacroParam::Expression(MacroExpression::IntLiteral(_)) => {
                            EnhASTType::Builtin(EnhBuiltinTypeKind::Integer)
                        }
                        MacroParam::Expression(MacroExpression::FloatLiteral(_)) => {
                            EnhASTType::Builtin(EnhBuiltinTypeKind::Float)
                        }
                        MacroParam::Expression(MacroExpression::StringLiteral(_)) => {
                            EnhASTType::Builtin(EnhBuiltinTypeKind::String)
                        }
                    };

                    match &ast_type {
                        EnhASTType::Generic(_, name, var_types) => {
                            if let Some(f) = typed_function_def {
                                let t = type_def_provider
                                    .get_type_from_custom_typed_type(
                                        f.resolved_generic_types.get(name, var_types).unwrap(),
                                    )
                                    .unwrap();
                                debug_i!("Function specified, found type {:?} for {name}", t);
                                Ok(t)
                            } else {
                                debug_i!("Function not specified, cannot find type {name}");
                                Ok(ast_type.clone())
                            }
                        }
                        EnhASTType::Custom {
                            namespace: _,
                            name,
                            param_types,
                            index: _,
                        } => {
                            let result = if let Some(f) = typed_function_def {
                                if let Some(t) = f.resolved_generic_types.get(name, param_types) {
                                    type_def_provider
                                        .get_type_from_typed_type(t)
                                        .ok_or(format!("name {name} t {t}"))
                                } else if let Some(t) =
                                    type_def_provider.get_type_from_typed_type_name(name)
                                {
                                    Ok(t)
                                } else {
                                    Ok(ast_type.clone())
                                }
                            } else {
                                Ok(ast_type.clone())
                            };

                            result
                        }
                        _ => Ok(ast_type),
                    }
                })
                .collect::<Result<Vec<EnhASTType>, String>>()?;

            // if found_debug {
            //     println!("  found debug {m} -> {}", SliceDisplay(&types));
            // }

            let function_name = if let Some(MacroParam::Plain(function_name)) = m.parameters.get(0)
            {
                function_name
            } else {
                return Err(format!("Cannot find function in macro : {m}"));
            };
            // TODO there's another way to do this?
            if function_name.contains('<') {
                let (namespace, index) = if let Some(function_def) = function_def {
                    (function_def.namespace.clone(), function_def.index.clone())
                } else if let Some(function_def) = typed_function_def {
                    (function_def.namespace.clone(), function_def.index.clone())
                } else {
                    return Err(format!(
                        "Cannot resolve generic parameters without a function : {m}"
                    ));
                };

                let fake_function_name = function_name.replace("_", "GENERICSEPARATORPLACEHOLDER");

                let (tokens, errors) = Lexer::new(format!("{fake_function_name}();")).process();

                let (module, errors) = Parser::new(tokens, errors).parse();

                if let Some(ASTStatement::ASTExpressionStatement(
                    ASTExpression::ASTFunctionCallExpression(call),
                    _,
                )) = module.body.first()
                {
                    let id = index.id();

                    let generics = call
                        .generics()
                        .iter()
                        .map(|it| {
                            if let ASTType::ASTCustomType {
                                name,
                                param_types: _,
                                position: _,
                            } = it
                            {
                                if let Some(f) = function_def {
                                    if let Some(t) = f
                                        .resolved_generic_types
                                        .clone()
                                        .remove_generics_prefix()
                                        .get(name, &Vec::new())
                                    {
                                        return t.clone();
                                    }
                                } else if let Some(f) = typed_function_def {
                                    if let Some(t) = f
                                        .resolved_generic_types
                                        .clone()
                                        .remove_generics_prefix()
                                        .get(name, &Vec::new())
                                    {
                                        if let Some(enh_type) =
                                            type_def_provider.get_type_from_typed_type(t)
                                        {
                                            return enh_type;
                                        }
                                    }
                                }
                            }
                            EnhASTType::from_ast(&namespace, id, it.clone(), None)
                        })
                        .collect::<Vec<_>>();

                    let df = DefaultFunctionCall::new(
                        &call
                            .function_name()
                            .replace("GENERICSEPARATORPLACEHOLDER", "_"),
                        types.clone(),
                        i,
                        generics,
                        call.associated_type().clone(),
                    );

                    result.push((m.clone(), df));
                } else {
                    return Err(format!(
                        "Cannot find function in macro : {m}\n{}",
                        SliceDisplay(&errors)
                    ));
                }
            } else {
                let associated_type_index = function_name.find(':');

                let associated_type = if let Some(index) = associated_type_index {
                    Some(function_name[0..index].to_string())
                } else {
                    None
                };

                result.push((
                    m.clone(),
                    DefaultFunctionCall::new(function_name, types, i, Vec::new(), associated_type),
                ));
            }
        }
        Ok(result)
    }

    /// Replaces the name of the function in a $call macro returned by `called_functions`
    ///
    /// Only the first call with that name is replaced, because another one in the same line could
    /// have arguments of different types, so it could be a call to a different function.
    /// It means that the macros must be replaced in the same order in which they are returned.
    pub fn replace_function_call(
        &self,
        source: &str,
        call_macro: &TextMacro,
        new_name: &str,
    ) -> String {
        if let Some(MacroParam::Plain(name)) = call_macro.parameters.first() {
            for (i, call) in source.match_indices("$call(") {
                let (before, parameters) = source.split_at(i + call.len());

                // the name must end here, otherwise it is only the start of the name of another function
                if let Some(after) = parameters.trim_start().strip_prefix(name.as_str())
                    && after.trim_start().starts_with([',', ')'])
                {
                    return format!("{before}{new_name}{after}");
                }
            }
        }

        source.to_owned()
    }

    fn parse_params(
        &self,
        s: &str,
        typed_function_def: Option<&ASTTypedFunctionDef>,
        function_def: Option<&EnhASTFunctionDef>,
        type_def_provider: &dyn TypeDefProvider,
        kinds: &Vec<MacroParamKind>,
    ) -> Result<Vec<MacroParam>, String> {
        let mut result = Vec::new();

        if kinds.is_empty() {
            return Ok(result);
        }

        enum State {
            None,
            Standard,
            StringLiteral,
            Bracket,
        }

        let mut state = State::None;
        let mut actual_param = String::new();

        let mut v_kind = &kinds[0];
        let mut kind = v_kind;
        for c in s.to_string().chars() {
            kind = if v_kind == &MacroParamKind::Expressions {
                &MacroParamKind::Expression
            } else {
                if result.len() >= kinds.len() {
                    return Err(format!("Too many parameters: {s} {:?}", kinds));
                }
                v_kind = &kinds[result.len()];
                if v_kind == &MacroParamKind::Expressions {
                    &MacroParamKind::Expression
                } else {
                    v_kind
                }
            };

            match state {
                State::Standard => {
                    // TODO other brackets?
                    if c == '<' {
                        actual_param.push(c);
                        state = State::Bracket;
                    } else if c == ',' {
                        let param = self.get_param(
                            &actual_param,
                            typed_function_def,
                            function_def,
                            type_def_provider,
                            kind,
                        )?;

                        result.push(param);

                        actual_param = String::new();
                        state = State::None;
                    } else {
                        actual_param.push(c);
                    }
                }
                State::None => {
                    if !c.is_whitespace() {
                        if c == '"' {
                            if kind != &MacroParamKind::Expression
                                && kind != &MacroParamKind::Expressions
                                && kind != &MacroParamKind::StringLiteral
                            {
                                return Err(
                                    "Unexpected string literal for not expression parameter."
                                        .to_owned(),
                                );
                            }
                            state = State::StringLiteral
                        } else if c != ',' {
                            actual_param.push(c);
                            state = State::Standard
                        }
                    }
                }
                State::StringLiteral => {
                    if c == '"' {
                        if kind == &MacroParamKind::StringLiteral {
                            result.push(MacroParam::StringLiteral(actual_param));
                        } else {
                            result.push(MacroParam::Expression(MacroExpression::StringLiteral(
                                actual_param,
                            )));
                        }
                        actual_param = String::new();
                        state = State::None;
                    } else {
                        actual_param.push(c);
                    }
                }
                State::Bracket => {
                    if c == '>' {
                        state = State::Standard;
                    }
                    actual_param.push(c);
                }
            }
        }

        match state {
            State::None => {}
            State::Standard => {
                let param = self.get_param(
                    &actual_param,
                    typed_function_def,
                    function_def,
                    type_def_provider,
                    kind,
                )?;
                result.push(param);
            }
            State::StringLiteral => {
                result.push(MacroParam::Expression(MacroExpression::StringLiteral(
                    actual_param,
                )));
            }
            State::Bracket => {
                return Err(format!("Unclosed bracked: {}", s));
            }
        }

        Ok(result)
    }

    fn get_param(
        &self,
        actual_param: &str,
        typed_function_def: Option<&ASTTypedFunctionDef>,
        function_def: Option<&EnhASTFunctionDef>,
        type_def_provider: &dyn TypeDefProvider,
        kind: &MacroParamKind,
    ) -> Result<MacroParam, String> {
        let p = actual_param.trim();

        match kind {
            MacroParamKind::Plain => {
                return Ok(MacroParam::Plain(p.to_string()));
            }
            MacroParamKind::Expression => {}
            MacroParamKind::Type => {}
            MacroParamKind::Expressions => {
                return Err(format!("Unsupported param: {}", actual_param));
            }
            MacroParamKind::StringLiteral => {
                if p.starts_with("\"") && p.ends_with("\"") {
                    return Ok(MacroParam::Expression(MacroExpression::StringLiteral(
                        p[1..p.len() - 1].to_string(),
                    )));
                } else {
                    return Err(format!(
                        "Unsupported param: {}, expected string literal",
                        actual_param
                    ));
                }
            }
        }

        let (context_generic_types, resolved_generic_types, id, namespace) =
            if let Some(f) = function_def {
                let mut context_generic_types = Vec::new(); //f.generic_types.clone();
                // TODO should we use var_types?
                for ((name, _var_types), _t) in f
                    .resolved_generic_types
                    .clone()
                    .remove_generics_prefix()
                    .iter()
                {
                    if !context_generic_types.contains(&name) {
                        context_generic_types.push(name.clone());
                    }
                }
                (
                    context_generic_types,
                    f.resolved_generic_types.clone().remove_generics_prefix(),
                    f.index.id(),
                    f.namespace.clone(),
                )
            } else if let Some(f) = typed_function_def {
                let mut context_generic_types = Vec::new();
                // TODO should we use var_types?
                for ((name, _var_types), _t) in f
                    .resolved_generic_types
                    .clone()
                    .remove_generics_prefix()
                    .iter()
                {
                    if !context_generic_types.contains(&name) {
                        context_generic_types.push(name.clone());
                    }
                }
                (
                    context_generic_types,
                    f.resolved_generic_types
                        .clone()
                        .remove_generics_prefix()
                        .to_enh(type_def_provider),
                    f.index.id(),
                    f.namespace.clone(),
                )
            } else {
                //return Err("To resolve types we need function_def or typed_function_def.".to_owned());
                (
                    Vec::new(),
                    EnhResolvedGenericTypes::new(),
                    &EnhModuleId::none(),
                    EnhASTNameSpace::global(),
                )
            };

        match kind {
            MacroParamKind::Expression => {
                if let Some(name) = p.strip_prefix('$') {
                    match typed_function_def {
                        None => match function_def {
                            None => {
                                panic!("Cannot resolve reference without a function {p}")
                            }
                            Some(f) => {
                                let (par_name, par_type, _par_typed_type) = self
                                    .parse_typed_argument(
                                        &f.namespace,
                                        name,
                                        None,
                                        type_def_provider,
                                        &context_generic_types,
                                        &f.resolved_generic_types.clone().remove_generics_prefix(),
                                        f.index.id(),
                                        Some(&f.original_name),
                                    )?;

                                if let Some(t) = par_type {
                                    Ok(MacroParam::Expression(MacroExpression::Ref(
                                        format!("${par_name}"),
                                        Some(t),
                                        None,
                                    )))
                                } else if let Some(par_type) = f
                                    .parameters
                                    .iter()
                                    .find(|par| par.name == par_name)
                                    .map(|it| it.ast_type.clone())
                                {
                                    Ok(MacroParam::Expression(MacroExpression::Ref(
                                        format!("${par_name}"),
                                        Some(par_type),
                                        None,
                                    )))
                                } else {
                                    panic!("Cannot find parameter {name} : {}", f.index);
                                }
                            }
                        },
                        Some(f) => {
                            let par_typed_type = f
                                .parameters
                                .iter()
                                .find(|par| par.name == name)
                                .map(|it| it.ast_type.clone());
                            let (par_name, par_type, par_typed_type) = self.parse_typed_argument(
                                &f.namespace,
                                name,
                                par_typed_type,
                                type_def_provider,
                                &context_generic_types,
                                &f.resolved_generic_types
                                    .to_enh(type_def_provider)
                                    .remove_generics_prefix(),
                                f.index.id(),
                                Some(&f.original_name),
                            )?;
                            if !f.parameters.iter().any(|it| it.name == par_name) {
                                match &f.body {
                                    ASTTypedFunctionBody::RASMBody(_body) => {}
                                    ASTTypedFunctionBody::NativeBody(body) => {
                                        println!("body\n{body}");
                                    }
                                }
                                Err(format!("Cannot find parameter {par_name}"))
                            } else {
                                Ok(MacroParam::Expression(MacroExpression::Ref(
                                    format!("${par_name}"),
                                    par_type,
                                    par_typed_type,
                                )))
                            }
                        }
                    }
                } else {
                    let (par_name, par_type, par_typed_type) = if let Some(f) = function_def {
                        self.parse_typed_argument(
                            &f.namespace,
                            p,
                            None,
                            type_def_provider,
                            &context_generic_types,
                            &f.resolved_generic_types.clone().remove_generics_prefix(),
                            f.index.id(),
                            Some(&f.original_name),
                        )?
                    } else if let Some(f) = typed_function_def {
                        self.parse_typed_argument(
                            &f.namespace,
                            p,
                            None,
                            type_def_provider,
                            &context_generic_types,
                            &&f.resolved_generic_types
                                .clone()
                                .to_enh(type_def_provider)
                                .remove_generics_prefix(),
                            &f.index.id(),
                            Some(&f.original_name),
                        )?
                    } else {
                        self.parse_typed_argument(
                            &EnhASTNameSpace::global(), // TODO is it correct?
                            p,
                            None,
                            type_def_provider,
                            &context_generic_types,
                            &EnhResolvedGenericTypes::new(),
                            &EnhModuleId::Other(String::new()), // TODO is it correct?
                            None,                               // TODO is it correct?
                        )?
                    };

                    if let Some(ast_type) = &par_type {
                        let typed_type = match par_typed_type {
                            Some(ptt) => Some(ptt),
                            None => typed_function_def
                                .map(|it| Self::resolve_type(ast_type, it, type_def_provider))
                                .transpose()?
                                .flatten(),
                        };

                        Ok(MacroParam::Expression(MacroExpression::Plain(
                            par_name,
                            par_type.clone(),
                            typed_type,
                        )))
                    } else {
                        Ok(MacroParam::Expression(MacroExpression::Plain(
                            par_name,
                            par_type.clone(),
                            par_typed_type,
                        )))
                    }
                }
            }
            MacroParamKind::Type => {
                let (enh_type, typed_type) = parse_type(
                    actual_param,
                    &context_generic_types,
                    type_def_provider,
                    &resolved_generic_types,
                    &id,
                    &namespace,
                    None,
                )?;

                return Ok(MacroParam::Type(
                    actual_param.to_owned(),
                    enh_type,
                    typed_type,
                ));
            }
            _ => {
                return Err("It should not happen".to_owned());
            }
        }
    }

    fn resolve_type(
        ast_type: &EnhASTType,
        function_def: &ASTTypedFunctionDef,
        type_def_provider: &dyn TypeDefProvider,
    ) -> Result<Option<ASTTypedType>, String> {
        if let EnhASTType::Custom {
            namespace: _,
            name,
            param_types,
            index: _,
        } = ast_type
        {
            if let Some(typed_type) = function_def
                .resolved_generic_types
                .clone()
                .remove_generics_prefix()
                .get(name, param_types)
            {
                Ok(Some(typed_type.clone()))
            } else if param_types.is_empty() {
                Ok(type_def_provider
                    .get_ast_typed_type_from_type_name(name, &function_def.namespace))
            } else {
                let resolved_types = param_types
                    .iter()
                    .map(|it| {
                        Self::resolve_type(it, function_def, type_def_provider).map(|to| {
                            if let Some(typed_type) = to {
                                match typed_type {
                                    ASTTypedType::Builtin(kind) => match kind {
                                        BuiltinTypedTypeKind::String => {
                                            EnhASTType::Builtin(EnhBuiltinTypeKind::String)
                                        }
                                        BuiltinTypedTypeKind::Integer => {
                                            EnhASTType::Builtin(EnhBuiltinTypeKind::Integer)
                                        }
                                        BuiltinTypedTypeKind::Boolean => {
                                            EnhASTType::Builtin(EnhBuiltinTypeKind::Boolean)
                                        }
                                        BuiltinTypedTypeKind::Char => {
                                            EnhASTType::Builtin(EnhBuiltinTypeKind::Char)
                                        }
                                        BuiltinTypedTypeKind::Float => {
                                            EnhASTType::Builtin(EnhBuiltinTypeKind::Float)
                                        }
                                        BuiltinTypedTypeKind::Lambda { .. } => {
                                            panic!()
                                        }
                                    },
                                    _ => type_def_provider
                                        .get_type_from_custom_typed_type(&typed_type)
                                        .unwrap(),
                                }
                            } else {
                                it.clone()
                            }
                        })
                    })
                    .collect::<Vec<_>>();

                let ast_type_to_resolve = EnhASTType::Custom {
                    namespace: ast_type.namespace().clone(),
                    name: name.clone(),
                    param_types: resolved_types
                        .into_iter()
                        .collect::<Result<Vec<_>, String>>()?,
                    index: EnhASTIndex::none(),
                }
                .fix_namespaces_with(&|ast_type| type_def_provider.get_real_namespace(ast_type));

                Ok(type_def_provider.get_ast_typed_type_from_enh_ast_type(&ast_type_to_resolve?))
            }
        } else {
            Ok(None)
        }
    }

    fn parse_typed_argument(
        &self,
        namespace: &EnhASTNameSpace,
        p: &str,
        typed_type: Option<ASTTypedType>,
        type_def_provider: &dyn TypeDefProvider,
        context_generic_types: &[String],
        resolved_generic_types: &EnhResolvedGenericTypes,
        id: &EnhModuleId,
        function_name_for_fix_generics: Option<&str>,
    ) -> Result<(String, Option<EnhASTType>, Option<ASTTypedType>), String> {
        //println!("parse_typed_argument namespace {namespace}, p {p}");
        // TODO the check of :: is a trick since function names could have ::, try to do it better
        let (par_name, par_type, par_typed_type) = if p.contains(':') && !p.contains("::") {
            let vec = p.split(':').collect::<Vec<_>>();
            let par_type_name = vec.get(1).unwrap().trim();
            let par_name = vec.first().unwrap().trim();

            let (ast_type, ast_typed_type) = parse_type(
                par_type_name,
                context_generic_types,
                type_def_provider,
                resolved_generic_types,
                id,
                namespace,
                function_name_for_fix_generics,
            )?;

            // if par_name == "error"
            //     && par_type_name == "IOError"
            //     && !type_def_provider.structs().is_empty()
            // {
            //     println!(
            //         "  parsing typed argument error: IOError -> {} {}",
            //         OptionDisplay(&ast_type),
            //         OptionDisplay(&ast_typed_type)
            //     );
            // }

            (par_name, ast_type, ast_typed_type)
        } else if let Some(t) = &typed_type {
            let ast_type = Self::typed_type_to_type(t, type_def_provider);
            (p, Some(ast_type), typed_type.clone())
        } else {
            (p, None, typed_type)
        };
        Ok((par_name.into(), par_type, par_typed_type))
    }

    fn typed_type_to_type(
        typed_type: &ASTTypedType,
        type_def_provider: &dyn TypeDefProvider,
    ) -> EnhASTType {
        match typed_type {
            ASTTypedType::Builtin(kind) => match kind {
                BuiltinTypedTypeKind::String => EnhASTType::Builtin(EnhBuiltinTypeKind::String),
                BuiltinTypedTypeKind::Integer => EnhASTType::Builtin(EnhBuiltinTypeKind::Integer),
                BuiltinTypedTypeKind::Boolean => EnhASTType::Builtin(EnhBuiltinTypeKind::Boolean),
                BuiltinTypedTypeKind::Char => EnhASTType::Builtin(EnhBuiltinTypeKind::Char),
                BuiltinTypedTypeKind::Float => EnhASTType::Builtin(EnhBuiltinTypeKind::Float),
                BuiltinTypedTypeKind::Lambda {
                    parameters,
                    return_type,
                } => EnhASTType::Builtin(EnhBuiltinTypeKind::Lambda {
                    parameters: parameters
                        .iter()
                        .map(|it| Self::typed_type_to_type(it, type_def_provider))
                        .collect::<Vec<_>>(),
                    return_type: Box::new(Self::typed_type_to_type(
                        return_type.borrow(),
                        type_def_provider,
                    )),
                }),
            },
            ASTTypedType::Enum { namespace: _, name } => type_def_provider
                .get_type_from_typed_type_name(name)
                .unwrap(),
            ASTTypedType::Struct { namespace: _, name } => type_def_provider
                .get_type_from_typed_type_name(name)
                .unwrap(),
            ASTTypedType::Type {
                namespace: _,
                name,
                body: _,
            } => type_def_provider
                .get_type_from_typed_type_name(name)
                .unwrap(),
            ASTTypedType::Unit => EnhASTType::Unit,
        }
    }

    pub fn eval_macro(
        &self,
        statics: &mut Statics,
        text_macro: &TextMacro,
        typed_function_def: Option<&ASTTypedFunctionDef>,
        pre_macro: bool,
        type_def_provider: &dyn TypeDefProvider,
        function_def: Option<&EnhASTFunctionDef>,
    ) -> Result<Option<String>, String> {
        let evaluator = self
            .evaluators
            .get(&text_macro.name)
            .unwrap_or_else(|| panic!("{} macro not found", &text_macro.name));

        if evaluator.is_pre_macro() == pre_macro {
            evaluator
                .eval_macro(
                    statics,
                    &text_macro,
                    typed_function_def,
                    type_def_provider,
                    function_def,
                )
                .map(|it| Some(it))
        } else {
            Ok(None)
        }
    }

    pub fn get_macros(
        &self,
        typed_function_def: Option<&ASTTypedFunctionDef>,
        function_def: Option<&EnhASTFunctionDef>,
        body: &str,
        type_def_provider: &dyn TypeDefProvider,
    ) -> Result<Vec<(TextMacro, usize)>, String> {
        self.get_macros_filter(
            typed_function_def,
            function_def,
            body,
            type_def_provider,
            &|_name, _params| true,
        )
    }

    pub fn get_macros_filter(
        &self,
        typed_function_def: Option<&ASTTypedFunctionDef>,
        function_def: Option<&EnhASTFunctionDef>,
        body: &str,
        type_def_provider: &dyn TypeDefProvider,
        filter: &dyn Fn(&str, &str) -> bool,
    ) -> Result<Vec<(TextMacro, usize)>, String> {
        let index = typed_function_def
            .map(|tfd| tfd.index.clone())
            .or_else(|| function_def.map(|fd| fd.index.clone()))
            .unwrap_or(EnhASTIndex::none());

        let mut result = Vec::new();

        let lines = body.lines();

        for (i, s) in lines.enumerate() {
            let stripped_comments = self
                .code_manipulator
                .remove_comments_from_line(s.to_string());
            let matches = RE.captures_iter(&stripped_comments);

            for cap in matches {
                let name = cap.get(1).unwrap().as_str();
                let parameters = cap.get(2).unwrap().as_str();
                let whole = cap.get(0).unwrap().as_str();

                if !filter(name, parameters) {
                    continue;
                }

                let evaluator = self
                    .evaluators
                    .get(name)
                    .unwrap_or_else(|| panic!("{} macro not found", name));

                let text_macro = TextMacro {
                    index: index.mv_down(i),
                    name: name.into(),
                    parameters: self
                        .parse_params(
                            parameters,
                            typed_function_def,
                            function_def,
                            type_def_provider,
                            &evaluator.get_parameters(),
                        )
                        .map_err(|e| format!("{}: {}", e, whole))?,
                };

                result.push((text_macro, i));
            }
        }
        Ok(result)
    }

    pub fn default_function_calls(
        &self,
        macro_name: &str,
    ) -> Result<Vec<DefaultFunctionCall>, String> {
        if let Some(tme) = self.evaluators.get(macro_name) {
            Ok(tme.default_function_calls())
        } else {
            Err(format!("Cannot find macro `{macro_name}`"))
        }
    }
}

struct TypeParserHelper {
    type_tokens: Vec<Token>,
}

impl TypeParserHelper {
    fn new(type_str: &str) -> Self {
        let lexer = Lexer::new(type_str.into());
        // TODO errors
        let (tokens, _errors) = lexer.process();
        Self {
            type_tokens: tokens,
        }
    }
}

impl ParserTrait for TypeParserHelper {
    fn get_i(&self) -> usize {
        0
    }

    fn get_token_n(&self, n: usize) -> Option<&Token> {
        self.type_tokens.get(n)
    }
}

pub trait TextMacroEval {
    fn eval_macro(
        &self,
        statics: &mut Statics,
        text_macro: &TextMacro,
        function_def: Option<&ASTTypedFunctionDef>,
        type_def_provider: &dyn TypeDefProvider,
        function_def: Option<&EnhASTFunctionDef>,
    ) -> Result<String, String>;

    /// Returns true if the macro is a pre-macro
    ///
    /// In some part of the code macros are evaluated in two steps, pre-macro and main macro,
    /// and in some other code, only main macro is evaluated.
    /// TODO: I don't really remember why...
    ///
    fn is_pre_macro(&self) -> bool;

    fn default_function_calls(&self) -> Vec<DefaultFunctionCall>;

    fn get_parameters(&self) -> Vec<MacroParamKind>;
}

pub fn get_type(
    namespace: &EnhASTNameSpace,
    orig_name: &str,
    type_def_provider: &dyn TypeDefProvider,
    function_def_opt: Option<&ASTTypedFunctionDef>,
) -> ASTTypedType {
    if let Some(f) = function_def_opt {
        // TODO we should parse orig_name it could be a type class (M<str>)
        if let Some(t) = f.resolved_generic_types.get(orig_name, &Vec::new()) {
            return t.clone();
        }
    }

    if let Some(s) = type_def_provider.get_struct_def_like_name(namespace, orig_name) {
        ASTTypedType::Struct {
            namespace: namespace.clone(),
            name: s.name.clone(),
        }
    } else if let Some(s) = type_def_provider.get_enum_def_like_name(namespace, orig_name) {
        ASTTypedType::Enum {
            namespace: namespace.clone(),
            name: s.name.clone(),
        }
    } else if let Some(s) = type_def_provider.get_type_def_like_name(namespace, orig_name) {
        ASTTypedType::Type {
            namespace: namespace.clone(),
            name: s.name.clone(),
            body: s.body.clone(),
        }
    } else if orig_name == "str" {
        ASTTypedType::Builtin(BuiltinTypedTypeKind::String)
    } else {
        panic!("Cannot find struct, enum or type {orig_name}");
    }
}

#[derive(Clone, Copy, Hash, Eq, PartialEq)]
pub enum RefType {
    Deref,
    AddRef,
}

impl RefType {
    pub fn function_name(&self) -> &'static str {
        match self {
            RefType::Deref => "deref",
            RefType::AddRef => "addRef",
        }
    }
}

pub struct AddRefMacro {
    code_gen: CodeGenAsm,
    ref_type: RefType,
    dereference_enabled: bool,
}

impl AddRefMacro {
    pub fn new(code_gen: CodeGenAsm, ref_type: RefType, dereference_enabled: bool) -> Self {
        Self {
            code_gen,
            ref_type,
            dereference_enabled,
        }
    }
}

impl TextMacroEval for AddRefMacro {
    fn eval_macro(
        &self,
        statics: &mut Statics,
        text_macro: &TextMacro,
        _typed_function_def: Option<&ASTTypedFunctionDef>,
        type_def_provider: &dyn TypeDefProvider,
        _function_def: Option<&EnhASTFunctionDef>,
    ) -> Result<String, String> {
        if !self.dereference_enabled {
            return Ok(String::new());
        }
        let (address, ast_typed_type) = match text_macro.parameters.get(0) {
            Some(MacroParam::Expression(MacroExpression::Plain(
                address,
                _ast_type,
                Some(ast_typed_type),
            ))) => (address, ast_typed_type),
            Some(MacroParam::Expression(MacroExpression::Ref(
                address,
                _ast_type,
                Some(ast_typed_type),
            ))) => (address, ast_typed_type),

            _ => panic!(
                "Error: addRef/deref macro, parameter 0 is not a typed expression: {}",
                text_macro.index
            ),
        };

        let type_name = match ast_typed_type {
            ASTTypedType::Builtin(BuiltinTypedTypeKind::String) => "str".to_string(),
            ASTTypedType::Struct { namespace: _, name } => name.clone(),
            ASTTypedType::Enum { namespace: _, name } => name.clone(),
            ASTTypedType::Type {
                namespace: _,
                name,
                body: _,
            } => name.clone(),
            _ => return Ok(String::new()),
        };

        let mut result = String::new();
        let descr = &format!("addref macro type {type_name}");

        match self.ref_type {
            RefType::Deref => result.push_str(&self.code_gen.call_deref(
                address,
                &type_name,
                descr,
                type_def_provider,
                statics,
            )),
            RefType::AddRef => {
                self.code_gen.call_add_ref(
                    &mut result,
                    address,
                    &type_name,
                    descr,
                    type_def_provider,
                    statics,
                );
            }
        }

        Ok(result)
    }

    fn is_pre_macro(&self) -> bool {
        false
    }

    fn default_function_calls(&self) -> Vec<DefaultFunctionCall> {
        Vec::new()
    }

    fn get_parameters(&self) -> Vec<MacroParamKind> {
        vec![MacroParamKind::Expression, MacroParamKind::StringLiteral]
    }
}

pub struct InlineRegistry {
    inline_functions: LinkedHashSet<String>,
}

impl InlineRegistry {
    pub fn add_to_statics(statics: &mut Statics, function: &ASTTypedFunctionDef) {
        if let Some(registry) = statics.any_mut::<InlineRegistry>() {
            registry.inline_functions.insert(function.name.clone());
        } else {
            let mut l = InlineRegistry {
                inline_functions: LinkedHashSet::new(),
            };
            l.inline_functions.insert(function.name.clone());
            statics.add_any(l);
        }
    }

    pub fn is_inline(statics: &Statics, function: &ASTTypedFunctionDef) -> bool {
        if let Some(registry) = statics.any::<InlineRegistry>() {
            registry.inline_functions.contains(&function.name)
        } else {
            false
        }
    }
}

pub struct InlineMacro;

impl InlineMacro {
    pub fn new() -> Self {
        Self
    }
}

impl TextMacroEval for InlineMacro {
    fn eval_macro(
        &self,
        statics: &mut Statics,
        _text_macro: &TextMacro,
        typed_function_def: Option<&ASTTypedFunctionDef>,
        _type_def_provider: &dyn TypeDefProvider,
        _function_def: Option<&EnhASTFunctionDef>,
    ) -> Result<String, String> {
        if let Some(f) = typed_function_def {
            InlineRegistry::add_to_statics(statics, &f);
            Ok(String::new())
        } else {
            Err("Cannot use the inline macro outside of a function.".to_owned())
        }
    }

    fn is_pre_macro(&self) -> bool {
        true
    }

    fn default_function_calls(&self) -> Vec<DefaultFunctionCall> {
        Vec::new()
    }

    fn get_parameters(&self) -> Vec<MacroParamKind> {
        Vec::new()
    }
}

#[cfg(test)]
mod tests {
    use crate::codegen::asm::code_gen_asm::CodeGenAsm;
    use crate::codegen::c::code_gen_c::CodeGenC;
    use crate::codegen::c::options::COptions;
    use crate::codegen::{AsmOptions, CodeGen};
    use rasm_parser::parser::ast::ASTModifiers;
    use rasm_utils::SliceDisplay;

    use crate::codegen::enh_ast::{
        EnhASTFunctionBody, EnhASTFunctionDef, EnhASTIndex, EnhASTNameSpace, EnhASTParameterDef,
        EnhASTType, EnhBuiltinTypeKind,
    };
    use crate::codegen::statics::{MemoryValue, Statics};
    use crate::codegen::text_macro::{MacroExpression, MacroParam, MacroParamKind, TextMacro};
    use crate::codegen::typedef_provider::DummyTypeDefProvider;
    use crate::enh_type_check::enh_resolved_generic_types::EnhResolvedGenericTypes;
    use crate::enh_type_check::typed_ast::{
        ASTTypedFunctionBody, ASTTypedFunctionDef, ASTTypedParameterDef, ASTTypedType,
        BuiltinTypedTypeKind, ResolvedGenericTypedTypes,
    };

    #[test]
    fn call() {
        let text_macro = TextMacro {
            index: EnhASTIndex::none(),
            name: "call".into(),
            parameters: vec![
                MacroParam::Plain("println".into()),
                MacroParam::StringLiteral("Hello world".into()),
            ],
        };

        let mut statics = Statics::new();

        let result = code_gen().get_text_macro_evaluator().eval_macro(
            &mut statics,
            &text_macro,
            None,
            false,
            &DummyTypeDefProvider::empty(),
            None,
        );

        assert_eq!(
            result,
            Ok(Some("; call macro, calling println\n    push dword [_s_1]\n    call println\n    add esp, 4\n".to_owned()))
        );
    }

    #[test]
    fn translate() {
        let mut statics = Statics::new();

        let result = code_gen()
            .get_text_macro_evaluator()
            .translate(
                &mut statics,
                None,
                None,
                "a line\n$call(nprint,10)\nanother line\n",
                false,
                &DummyTypeDefProvider::empty(),
            )
            .unwrap();

        assert_eq!(
            result,
            "a line\n; call macro, calling nprint\n    push dword 10\n    call nprint\n    add esp, 4\n\nanother line\n"
        );
    }

    #[test]
    fn parse_string_par() {
        let mut statics = Statics::new();

        let result = code_gen()
            .get_text_macro_evaluator()
            .translate(
                &mut statics,
                None,
                None,
                "a line\n$call(println, \"Hello, world\")\nanother line\n",
                false,
                &DummyTypeDefProvider::empty(),
            )
            .unwrap();

        assert_eq!(
            statics.get("_sv_0"),
            Some(&MemoryValue::StringValue("Hello, world".into()))
        );

        assert_eq!(
            result,
            "a line\n; call macro, calling println\n    push dword [_s_1]\n    call println\n    add esp, 4\n\nanother line\n"
        );
    }

    #[test]
    fn parse_generic_function_par() {
        let result = code_gen()
            .get_text_macro_evaluator()
            .parse_params(
                "Ok<int,str>, 10",
                None,
                None,
                &DummyTypeDefProvider::empty(),
                &vec![MacroParamKind::Plain, MacroParamKind::Expression],
            )
            .unwrap();

        assert_eq!(
            format!("{}", SliceDisplay(&result)),
            "Plain(Ok<int,str>), Expression(Plain(10))"
        );
    }

    #[test]
    fn parse_ref_par() {
        let mut statics = Statics::new();

        let function_def = ASTTypedFunctionDef {
            namespace: EnhASTNameSpace::global(),
            name: "aFun".into(),
            original_name: "aFun".into(),
            parameters: vec![ASTTypedParameterDef {
                name: "s".into(),
                ast_type: ASTTypedType::Builtin(BuiltinTypedTypeKind::String),
                ast_index: EnhASTIndex::none(),
            }],
            body: ASTTypedFunctionBody::NativeBody("".into()),
            resolved_generic_types: ResolvedGenericTypedTypes::new(),
            return_type: ASTTypedType::Unit,
            index: EnhASTIndex::none(),
        };

        let result = code_gen()
            .get_text_macro_evaluator()
            .translate(
                &mut statics,
                Some(&function_def),
                None,
                "a line\n$call(println, $s)\nanother line\n",
                false,
                &DummyTypeDefProvider::empty(),
            )
            .unwrap();

        assert_eq!(
            result,
            "a line\n; call macro, calling println\n    push dword $s\n    call println\n    add esp, 4\n\nanother line\n"
        );
    }

    #[test]
    fn parse_ref_par_c() {
        let mut statics = Statics::new();

        let function_def = ASTTypedFunctionDef {
            namespace: EnhASTNameSpace::global(),
            name: "aFun".into(),
            original_name: "aFun".into(),
            parameters: vec![ASTTypedParameterDef {
                name: "s".into(),
                ast_type: ASTTypedType::Builtin(BuiltinTypedTypeKind::String),
                ast_index: EnhASTIndex::none(),
            }],
            body: ASTTypedFunctionBody::NativeBody("".into()),
            resolved_generic_types: ResolvedGenericTypedTypes::new(),
            return_type: ASTTypedType::Unit,
            index: EnhASTIndex::none(),
        };

        let result = code_gen()
            .get_text_macro_evaluator()
            .translate(
                &mut statics,
                Some(&function_def),
                None,
                "a line\n$ccall(printf, $s)\nanother line\n",
                false,
                &DummyTypeDefProvider::empty(),
            )
            .unwrap();

        assert_eq!(
            result,
            "a line\n; ccall macro, calling printf\n    push   edx\n    push   ebx\n    push   ecx\n    mov   dword ebx, esp\n    sub   esp, 4\n    and   esp,0xfffffff0\n    mov dword eax, $s\n    mov dword eax, [eax]\n   mov dword [esp+0], eax\n\n    call printf\n    mov   esp,ebx\n    pop   ecx\n    pop   ebx\n    pop   edx\n\nanother line\n"
        );
    }

    #[test]
    fn test() {
        let mut statics = Statics::new();

        let result = code_gen()
            .get_text_macro_evaluator()
            .translate(
                &mut statics,
                None,
                None,
                "mov     eax, 1          ; $call(any)",
                false,
                &DummyTypeDefProvider::empty(),
            )
            .unwrap();

        assert_eq!(result, "mov     eax, 1          ; $call(any)");
    }

    #[test]
    fn test_get_macros() {
        let function_def = ASTTypedFunctionDef {
            namespace: EnhASTNameSpace::global(),
            name: "aFun".into(),
            original_name: "aFun".into(),
            parameters: vec![ASTTypedParameterDef {
                name: "s".into(),
                ast_type: ASTTypedType::Builtin(BuiltinTypedTypeKind::String),
                ast_index: EnhASTIndex::none(),
            }],
            body: ASTTypedFunctionBody::NativeBody("".into()),
            resolved_generic_types: ResolvedGenericTypedTypes::new(),
            return_type: ASTTypedType::Unit,
            index: EnhASTIndex::none(),
        };

        let macros = code_gen()
            .get_text_macro_evaluator()
            .get_macros(
                Some(&function_def),
                None,
                "$call(slen, $s)",
                &DummyTypeDefProvider::empty(),
            )
            .unwrap();

        let (m, _i) = macros.get(0).unwrap();
        let param = m.parameters.get(1).unwrap();
        match param {
            MacroParam::Plain(_) => panic!("plain"),
            MacroParam::StringLiteral(_) => panic!("string literal"),
            MacroParam::Expression(MacroExpression::Ref(r, _, _)) => assert_eq!(r, "$s"),
            MacroParam::Expression(_) => panic!("expression"),
            MacroParam::Type(_, _, _) => panic!("type"),
        }
    }

    #[test]
    #[ignore]
    fn translate_typed() {
        let mut statics = Statics::new();

        let result = code_gen()
            .get_text_macro_evaluator()
            .translate(
                &mut statics,
                None,
                None,
                "$call(List_0_addRef,eax:List_0)",
                false,
                &DummyTypeDefProvider::empty(),
            )
            .unwrap();

        assert_eq!(
            result,
            "; call macro, calling List_0_addRef\n    push dword eax\n    call List_0_addRef\n    add esp, 4\n"
        );
    }

    #[test]
    fn translate_ref_to_par_overridden() {
        let code_gen = code_gen();

        let function_def = EnhASTFunctionDef {
            name: "aFun".into(),
            original_name: "aFun".into(),
            parameters: vec![EnhASTParameterDef {
                name: "s".into(),
                ast_type: EnhASTType::Builtin(EnhBuiltinTypeKind::String),
                ast_index: EnhASTIndex::none(),
            }],
            body: EnhASTFunctionBody::NativeBody("".into()),
            generic_types: Vec::new(),
            return_type: EnhASTType::Unit,
            index: EnhASTIndex::none(),
            resolved_generic_types: EnhResolvedGenericTypes::new(),
            modifiers: ASTModifiers::Private,
            namespace: EnhASTNameSpace::global(),
            rank: 0,
            associated_type: None,
        };

        let result = code_gen.get_text_macro_evaluator().get_macros(
            None,
            Some(&function_def),
            "$call(List_0_addRef,$s:int)",
            &DummyTypeDefProvider::empty(),
        );

        assert_eq!(
            "$call(Plain(List_0_addRef), Expression(Ref($s, Some(int), None)))",
            &format!(
                "{}",
                SliceDisplay(&result.unwrap().iter().map(|(a, _)| a).collect::<Vec<_>>())
            ),
        );
    }

    fn code_gen() -> CodeGenAsm {
        CodeGenAsm::new(AsmOptions::default(), false, false)
    }

    #[test]
    fn replace_function_call() {
        let evaluator = CodeGenC::new(COptions::default(), false, false).get_text_macro_evaluator();

        let mut code =
            "$call(print, 1); $call(println, 2); $call(println, \"a\"); $call(None<int, str>);"
                .to_owned();

        let macros = evaluator
            .get_macros(None, None, &code, &DummyTypeDefProvider::empty())
            .unwrap();

        for (i, (m, _)) in macros.iter().enumerate() {
            code = evaluator.replace_function_call(&code, m, &format!("fn_{i}"));
        }

        assert_eq!(
            code,
            "$call(fn_0, 1); $call(fn_1, 2); $call(fn_2, \"a\"); $call(fn_3);"
        );
    }

    #[test]
    fn parse_param() {
        let function_def = ASTTypedFunctionDef {
            namespace: EnhASTNameSpace::global(),
            name: "f".to_string(),
            original_name: String::new(),
            parameters: vec![ASTTypedParameterDef {
                name: "par".to_string(),
                ast_type: ASTTypedType::Builtin(BuiltinTypedTypeKind::Integer),
                ast_index: EnhASTIndex::none(),
            }],
            return_type: ASTTypedType::Unit,
            body: ASTTypedFunctionBody::RASMBody(Vec::new()),
            resolved_generic_types: ResolvedGenericTypedTypes::new(),
            index: EnhASTIndex::none(),
        };

        let result = CodeGenC::new(COptions::default(), false, false)
            .get_text_macro_evaluator()
            .get_macros(
                Some(&function_def),
                None,
                "($call(aFun,$par))->value",
                &DummyTypeDefProvider::empty(),
            )
            .unwrap();

        assert_eq!(
            format!("{}", result.get(0).unwrap().0),
            "$call(Plain(aFun), Expression(Ref($par, Some(int), Some(int))))"
        );
    }
}

pub fn parse_type(
    ast_type_name: &str,
    context_generic_types: &[String],
    type_def_provider: &dyn TypeDefProvider,
    resolved_generic_types: &EnhResolvedGenericTypes,
    id: &EnhModuleId,
    namespace: &EnhASTNameSpace,
    function_name_for_fix_generics: Option<&str>,
) -> Result<(Option<EnhASTType>, Option<ASTTypedType>), String> {
    if ast_type_name == "int" {
        Ok((
            Some(EnhASTType::Builtin(EnhBuiltinTypeKind::Integer)),
            Some(ASTTypedType::Builtin(BuiltinTypedTypeKind::Integer)),
        ))
    } else if ast_type_name == "str" {
        Ok((
            Some(EnhASTType::Builtin(EnhBuiltinTypeKind::String)),
            Some(ASTTypedType::Builtin(BuiltinTypedTypeKind::String)),
        ))
    } else if ast_type_name == "float" {
        Ok((
            Some(EnhASTType::Builtin(EnhBuiltinTypeKind::Float)),
            Some(ASTTypedType::Builtin(BuiltinTypedTypeKind::Float)),
        ))
    } else {
        let parser = TypeParserHelper::new(ast_type_name);
        let type_parser = TypeParser::new(&parser);

        match type_parser.try_parse_ast_type(0, context_generic_types)? {
            None => return Err(format!("Unsupported type {ast_type_name}")),
            Some((ref ast_type, _)) => {
                // if ast_type_name == "IOError" {
                //     println!("  from namespace {namespace} found IOError");
                // }
                if let Some(t) = type_def_provider.get_ast_typed_type_from_ast_type(
                    ast_type,
                    id,
                    namespace,
                    resolved_generic_types,
                ) {
                    // if ast_type_name == "IOError" {
                    //     println!("  FOUND");
                    // }
                    Ok((
                        type_def_provider.get_type_from_typed_type(&t),
                        Some(t.clone()),
                    ))
                } else {
                    // TODO here the namespace is not correct
                    let eh_ast_type = EnhASTType::from_ast(
                        namespace,
                        id,
                        ast_type.clone(),
                        function_name_for_fix_generics,
                    );
                    let t = if ast_type.is_generic() {
                        if let Some(t) = substitute(
                            &eh_ast_type.clone().remove_generics_prefix(),
                            resolved_generic_types,
                        ) {
                            t
                        } else {
                            return Err(format!(
                                "Failed to substitute {eh_ast_type} with {resolved_generic_types}"
                            ));
                        }
                    } else {
                        eh_ast_type
                    };

                    Ok((
                        Some(t.clone()),
                        type_def_provider.get_ast_typed_type_from_enh_ast_type_like(&t),
                    ))
                }
            }
        }
    }
}
