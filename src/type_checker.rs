//use crate::ast::Decl;
//use crate::ast::*;
//use core::panic;
//use std::collections::HashMap;
//use std::fmt::Display;
//
//macro_rules! check_err{
//    ($e:expr, $t:expr) => {
//        if $e != $t {
//            Err(format!("Given type of: {}, but expected type of: {}", $e, $t))
//        } else {
//            Ok(())
//        }
//    };
//}
//
//#[derive(Debug, Clone, PartialEq, Eq)]
//enum TypeEnum {
//    Int64,
//    Int32,
//    Float64,
//    Float32,
//    Bool,
//    String,
//    Fn(Vec<TypeEnum>, TypeEnum),
//    Atomic,
//    Expression,
//    Statement,
//    Decl,
//    Trait,
//    Import,
//    Reference(Box<TypeEnum>),
//    MutableReference(Box<TypeEnum>),
//    Tuple(Vec<TypeEnum>),
//    Generic(String, Vec<TypeEnum>),
//    Custom(String),
//}
//impl Display for TypeEnum {
//    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
//        match self {
//            TypeEnum::Int64 => write!(f, "Int64"),
//            TypeEnum::Int32 => write!(f, "Int32"),
//            TypeEnum::Float64 => write!(f, "Float64"),
//            TypeEnum::Float32 => write!(f, "Float32"),
//            TypeEnum::Bool => write!(f, "Bool"),
//            TypeEnum::String => write!(f, "String"),
//            TypeEnum::Fn(args, ret) => {
//                let arg_strs: Vec<String> = args.iter().map(|a| format!("{}", a)).collect();
//                write!(f, "Fn({}, {})", arg_strs.join(", "), ret)
//            }
//            TypeEnum::Atomic => write!(f, "Atomic"),
//            TypeEnum::Expression => write!(f, "Expression"),
//            TypeEnum::Statement => write!(f, "Statement"),
//            TypeEnum::Decl => write!(f, "Decl"),
//            TypeEnum::Trait => write!(f, "Trait"),
//            TypeEnum::Import => write!(f, "Import"),
//            TypeEnum::Reference(inner) => write!(f, "Reference({})", inner),
//            TypeEnum::MutableReference(inner) => write!(f, "MutableReference({})", inner),
//            TypeEnum::Tuple(elements) => {
//                let element_strs: Vec<String> = elements.iter().map(|e| format!("{}", e)).collect();
//                write!(f, "Tuple({})", element_strs.join(", "))
//            }
//            TypeEnum::Generic(name, params) => {
//                let param_strs: Vec<String> = params.iter().map(|p| format!("{}", p)).collect();
//                write!(f, "Generic({}, {})", name, param_strs.join(", "))
//            }
//            TypeEnum::Custom(name) => write!(f, "Custom({})", name),
//        }
//    }
//}
//struct TcEnv {
//    Scopes: Vec<HashMap<String, TypeEnum>>,
//    UserTypes: HashMap<String, TypeEnum>,
//}
//
//impl TcEnv {
//    fn init() -> TcEnv {
//        TcEnv {
//            Scopes: Vec::new(),
//            UserTypes: HashMap::new(),
//        }
//    }
//    fn drop_scope(&mut self) {
//        self.Scopes.pop();
//    }
//    fn push_scope(&mut self, name: String) {
//        self.Scopes.push(HashMap::new());
//    }
//    fn push_name(&mut self, name: String, ty: TypeEnum) -> bool {
//        match self.Scopes.last_mut().unwrap().insert(name, ty) {
//            Some(_) => panic!("Name already exists in the current scope"),
//            None => true,
//        }
//    }
//    fn lookup(&self, expression: &String) -> Option<TypeEnum> {
//        for scope in self.Scopes.iter().rev() {
//            if let Some(ty) = scope.get(expression) {
//                return Some(ty.clone());
//            }
//        }
//        None
//    }
//    // Tries to represent inference rules Γ⊢x: t | Γ(x)=t
//    fn it_follows_that(&self, expression: &String, has_type: TypeEnum) -> bool {
//        // |- : it follows that expression has type of 'a
//        match self.lookup(expression) {
//            Some(ty) => ty == has_type,
//            None => false,
//        }
//    }
//    fn define_axiom(&mut self, name: String, ty: TypeEnum) {
//        // Axioms are global truths and must be provably true to be added to the environment
//        self.UserTypes.insert(name, ty);
//    }
//}
//
//pub fn type_check(root: &Program) -> Program {
//    let mut type_env: TcEnv = TcEnv::init();
//    let prog = Program { decls: Vec::new() };
//    check_decl(&mut type_env, &root.decls);
//    prog
//}
//
//fn check_decl(type_env: &mut TcEnv, decls: &Vec<Decl>) {
//    for declaration in decls {
//        match declaration {
//            Decl::Function(name, params, opt_ret, fn_body) => {
//                check_fn(type_env, name.clone(), &params, &opt_ret, &fn_body)
//            }
//            //Decl::AsyncFunction(name, params, opt_ret, fn_body) => {}
//            //Decl::Struct(name, ty_params, members) => {}
//            //Decl::Enum(name, fields) => {}
//            //Decl::Trait(name, methods) => {}
//            //Decl::Impl(Name, decls) => {}
//            //Decl::ImplTrait(trait_name, target, decls) => {}
//            //Decl::Let(name, opt_type_expr, expr) => {}
//            //Decl::LetMut(name, opt_type_expr, expr) => {}
//            //Decl::Import(path) => {}
//            //Decl::DerivedStruct(names, decls) => {}
//            _ => {}
//        }
//    }
//}
//
//fn check_fn(
//    type_env: &mut TcEnv,
//    name: String,
//    params: &Vec<(String, Option<TypeExpr>)>,
//    opt_ret: &Option<TypeExpr>,
//    fn_body: &Vec<Stmt>,
//) {
//    // Check parameter types
//    for (param_name, opt_param_type) in params {
//        if let Some(param_type) = opt_param_type {
//            let param_type_enum = eval(param_type);
//            type_env.push_name(param_name.clone(), param_type_enum);
//        } else {
//            panic!("Parameter {} must have a type annotation", param_name);
//        }
//    }
//
//    // Check return type
//    if let Some(ret_type) = opt_ret {
//        let ret_type_enum = eval(type_env, ret_type);
//        // We can store the function's return type in the environment if needed
//        type_env.push_name(name.clone(), TypeEnum::Fn);
//    } else {
//        panic!("Function {} must have a return type annotation", name);
//    }
//
//    // Check function body
//    for stmt in fn_body {
//        check_stmt(type_env, stmt);
//    }
//}
//
//fn eval(type_expr: &TypeExpr) -> TypeEnum {
//    match type_expr {
//        TypeExpr::Int64 => TypeEnum::Int64,
//        TypeExpr::Int32 => TypeEnum::Int32,
//        TypeExpr::Float64 => TypeEnum::Float64,
//        TypeExpr::Float32 => TypeEnum::Float32,
//        TypeExpr::Bool => TypeEnum::Bool,
//        TypeExpr::String => TypeEnum::String,
//        TypeExpr::Custom(name) => TypeEnum::Custom(name.clone()),
//        TypeExpr::Generic(name, params) => TypeEnum::Generic(name.clone(), params.iter().map(eval).collect()),
//        TypeExpr::MutableReference(inner) => TypeEnum::MutableReference(Box::new(eval(inner))),
//        TypeExpr::Reference(inner) => TypeEnum::Reference(Box::new(eval(inner))),
//        TypeExpr::Tuple(elements) => TypeEnum::Tuple(elements.iter().map(eval).collect()),
//        _=> panic!("Unsupported type expression: {:?}", type_expr),
//    }
//}
//
//fn check_stmt(type_env: &mut TcEnv, stmt: &Stmt) {
//    match stmt {
//        Stmt::Expr(expr) => { check_expr(type_env, expr); }
//        Stmt::LetDecl(name, opt_type_expr, expr) => {
//            let expr_type = check_expr(type_env, expr);
//            if let Some(type_expr) = opt_type_expr {
//                let declared_type = eval(type_expr);
//                if expr_type != declared_type {
//                    panic!("Type mismatch for variable {}: expected {}, got {}", name, declared_type, expr_type);
//                }
//                type_env.push_name(name.clone(), declared_type);
//            } else {
//                type_env.push_name(name.clone(), expr_type);
//            }
//        }
//        _ => {}
//    }
//}
//
//fn check_expr(type_env: &mut TcEnv, expr: &Expr) -> TypeEnum {
//    match expr {
//        Expr::Identifier(name) => {
//            // Look up the identifier in the environment
//            match type_env.lookup(name) {
//                Some(ty) => ty,
//                None => panic!("Undefined variable: {}", name),
//            }
//        }
//        Expr::Number(number) => {
//            match number {
//                Number::Int64(_) => TypeEnum::Int64,
//                Number::Int32(_) => TypeEnum::Int32,
//                Number::Float64(_) => TypeEnum::Float64,
//                Number::Float32(_) => TypeEnum::Float32,
//            }
//        }
//        Expr::String(name) => TypeEnum::String,
//        Expr::Reference(inner) => {
//            let inner_type = check_expr(type_env, inner);
//            TypeEnum::Reference(Box::new(inner_type))
//        },
//        Expr::MutReference(inner) => {
//            let inner_type = check_expr(type_env, inner);
//            TypeEnum::MutableReference(Box::new(inner_type))
//        },
//        Expr::Tuple(elements) => {
//            let element_types: Vec<TypeEnum> = elements.iter().map(|e| check_expr(type_env, e)).collect();
//            TypeEnum::Tuple(element_types)
//        },
//        Expr::Call(ret_type, args) => {
//            let callee_type = check_expr(type_env, ret_type);
//            if let TypeEnum::Fn = callee_type {
//                for arg in args {
//                    check_expr(type_env, arg);
//                }
//                TypeEnum::Fn
//            } else {
//                panic!("Attempted to call a non-function type: {}", callee_type);
//            }
//        },
//        Expr::AssocCall(t_name, f_name, args) => {
//            match type_env.lookup(t_name) {
//                Some(ty) => {
//                    for arg in args {
//                        check_err!(check_expr(type_env, arg), TypeEnum::Custom(t_name.clone()));
//                    }
//                    TypeEnum::Fn
//                },
//                None => panic!("Undefined type: {}", t_name),
//            }
//        },
//        Expr::MethodCall(receiver, method_name, args) => {
//            let receiver_type = check_expr(type_env, receiver);
//            for arg in args {
//                check_expr(type_env, arg);
//            }
//            TypeEnum::Fn
//        },
//        Expr::StructLit(name, fields) => {
//            // Look up the struct in the environment
//            match type_env.lookup(name) {
//                Some(ty) => ty,
//                None => panic!("Undefined struct: {}", name),
//            }
//        },
//        Expr::Closure(params, body) => {
//            // For simplicity, we won't handle closure captures or return types here
//            for stmt in body {
//                check_stmt(type_env, stmt);
//            }
//            TypeEnum::Fn
//        },
//        Expr::Variant(name, inner) => {
//            if let Some(inner_expr) = inner {
//                check_expr(type_env, inner_expr);
//            }
//            TypeEnum::Custom(name.clone())
//        },
//        Expr::Pipe(left, right) => {
//            check_expr(type_env, left);
//            check_expr(type_env, right);
//            TypeEnum::Fn
//        },
//        Expr::Index(container, index) => {
//            let container_type = check_expr(type_env, container);
//            check_expr(type_env, index);
//            container_type
//        },
//        Expr::FieldAccess(expr, field_name) => {
//            check_expr(type_env, expr)
//        },
//        Expr::DotAccess(expr, field_name) => {
//            check_expr(type_env, expr)
//        },
//        Expr::Add(lh_expr, rh_expr) => {
//            let resolve_ty = check_expr(type_env, lh_expr);
//            check_err!(resolve_ty, check_expr(type_env, rh_expr));
//            resolve_ty
//        },
//        Expr::Sub(lh_expr, rh_expr) => {
//            let resolve_ty = check_expr(type_env, lh_expr);
//            check_err!(resolve_ty, check_expr(type_env, rh_expr));
//            resolve_ty
//        },
//        Expr::Mul(lh_expr, rh_expr) => {
//            let resolve_ty = check_expr(type_env, lh_expr);
//            check_err!(resolve_ty, check_expr(type_env, rh_expr));
//            resolve_ty
//        },
//        Expr::Div(lh_expr, rh_expr) => {
//            let resolve_ty = check_expr(type_env, lh_expr);
//            check_err!(resolve_ty, check_expr(type_env, rh_expr));
//            resolve_ty
//        },
//        Expr::Concat(lh_expr, rh_expr) => {
//            let resolve_ty = check_expr(type_env, lh_expr);
//            check_err!(resolve_ty, check_expr(type_env, rh_expr));
//            resolve_ty
//        },
//        Expr::LogicalOr(lh_expr, rh_expr) => {
//            check_err!(check_expr(type_env, lh_expr), check_expr(type_env, rh_expr));
//            TypeEnum::Bool
//        },
//        Expr::LogicalAnd(lh_expr, rh_expr) => {
//            check_err!(check_expr(type_env, lh_expr), check_expr(type_env, rh_expr));
//            TypeEnum::Bool
//        },
//        Expr::Equal(lh_expr, rh_expr) => {
//            check_err!(check_expr(type_env, lh_expr), check_expr(type_env, rh_expr));
//            TypeEnum::Bool
//        },
//        Expr::NotEqual(lh_expr, rh_expr) => {
//            check_err!(check_expr(type_env, lh_expr), check_expr(type_env, rh_expr));
//            TypeEnum::Bool
//        },
//        Expr::Less(lh_expr, rh_expr) => {
//            check_err!(check_expr(type_env, lh_expr),check_expr(type_env, rh_expr));
//            TypeEnum::Bool
//        },
//        Expr::LessEq(lh_expr, rh_expr) => {
//            check_err!(check_expr(type_env, lh_expr),check_expr(type_env, rh_expr));
//            TypeEnum::Bool
//        },
//        Expr::Greater(lh_expr, rh_expr) => {
//            check_err!(check_expr(type_env, lh_expr), check_expr(type_env, rh_expr));
//            TypeEnum::Bool
//        },
//        Expr::GreaterEq(lh_expr, rh_expr) => {
//            check_err!(check_expr(type_env, lh_expr), check_expr(type_env, rh_expr));
//            TypeEnum::Bool
//        },
//        Expr::Or(lh_expr, rh_expr) => {
//            check_err!(check_expr(type_env, lh_expr), check_expr(type_env, rh_expr));
//            TypeEnum::Bool
//        },
//        Expr::And(lh_expr, rh_expr) => {
//            check_err!(check_expr(type_env, lh_expr), check_expr(type_env, rh_expr));
//            TypeEnum::Bool
//        },
//        Expr::Xor(lh_expr, rh_expr) => {
//            check_err!(check_expr(type_env, lh_expr), check_expr(type_env, rh_expr));
//            TypeEnum::Bool
//        },
//        Expr::Nor(lh_expr, rh_expr) => {
//            check_err!(check_expr(type_env, lh_expr), check_expr(type_env, rh_expr));
//            TypeEnum::Bool
//        },
//        _ => panic!("Unsupported expression: {:?}", expr),
//    }
//}

//fn check_struct(struct_repr: Decl::Struct) {}

//fn check_enum(enum_repr: Decl::Enum) {}

//fn check_trait(trait_repr: Decl::Trait) {}

//fn check_impl(implement: Decl::Impl) {}

//fn check_impl_trait(impl_trait: Decl::ImplTrait) {}

//fn check_let(let_repr: Decl::Let) {}

//fn check_let_mut(let_repr: Decl::LetMut) {}

//fn check_import(import: Decl::Import) {}

//fn check_deriverd(derived: Decl::DerivedStruct) {}
