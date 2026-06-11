use crate::component::group::StructOrEnum;
use crate::repr::{Multiplier, CssItem, CssRepr, CssTree, CssType, CssTypeRepr};
use proc_macro2::Ident;
use syn::__private::ToTokens;
use syn::parse::Parse;
use syn::punctuated::Punctuated;
use syn::{parse_quote, Attribute, Field, Fields, FieldsUnnamed, Type};

/// Standard derives placed on every generated struct and enum.
fn derive_attrs() -> Vec<Attribute> {
    vec![parse_quote!(#[derive(Debug, Clone, PartialEq)])]
}

/// A doc comment describing where this type came from. Genuine CSS
/// property/value names (lowercase, hyphenated) are cited directly; synthesized
/// names for anonymous sub-groups get a generic note instead of a misleading
/// `` `fooGroup0Group1` `` reference.
fn doc_attr(name: &str) -> Attribute {
    let doc = if is_real_css_name(name) {
        format!(" Generated from the CSS `{}` definition.", name)
    } else {
        " Generated from an anonymous group in the CSS grammar.".to_string()
    };
    parse_quote!(#[doc = #doc])
}

/// True when `name` looks like a real CSS identifier rather than a synthesized
/// PascalCase union name or a `Group<N>` fallback.
fn is_real_css_name(name: &str) -> bool {
    !name.is_empty()
        && !name.contains("Group")
        && !name.chars().any(|c| c.is_ascii_uppercase())
}

fn type_attrs(name: &str) -> Vec<Attribute> {
    let mut attrs = vec![doc_attr(name)];
    attrs.extend(derive_attrs());
    attrs
}

impl CssType {
    pub fn to_type(&self) -> StructOrEnum {
        match &self.repr {
            CssTypeRepr::Enum(variants) => {
                let mut enum_variants = Punctuated::new();

                for (name, tree) in variants {
                    let fields = tree.to_fields(self.is_aloao);
                    enum_variants.push(syn::Variant {
                        attrs: Vec::new(),
                        ident: Ident::new(name, proc_macro2::Span::call_site()),
                        fields,
                        discriminant: None,
                    });
                }

                StructOrEnum::Enum(syn::ItemEnum {
                    attrs: type_attrs(&self.name),
                    vis: syn::Visibility::Inherited,
                    enum_token: Default::default(),
                    ident: Ident::new(&self.id, proc_macro2::Span::call_site()),
                    generics: Default::default(),
                    brace_token: Default::default(),
                    variants: enum_variants,
                })
            }
            CssTypeRepr::Struct(fields) => {
                let fields = fields.to_fields(self.is_aloao);
                StructOrEnum::Struct(syn::ItemStruct {
                    attrs: type_attrs(&self.name),
                    vis: syn::Visibility::Inherited,
                    struct_token: Default::default(),
                    ident: Ident::new(&self.id, proc_macro2::Span::call_site()),
                    generics: Default::default(),
                    fields,
                    semi_token: Some(Default::default()),
                })
            }
        }
    }
}

impl CssTree {
    pub fn to_fields(&self, is_aloao: bool) -> Fields {
        if self.items.is_empty() {
            return Fields::Unit;
        }

        // Prefer self-describing named fields when we can derive a good name for
        // every component (e.g. `Foo { width: Option<..>, color: Option<..> }`
        // instead of `Foo(Option<..>, Option<..>)`).
        if let Some(named) = self.named_field_idents(is_aloao) {
            let mut fields = Punctuated::new();
            let mut produced = self.produced_types(is_aloao).into_iter();

            for ident in named {
                let ty = produced.next().expect("named layout matches produced types");
                fields.push(Field {
                    attrs: Vec::new(),
                    vis: syn::Visibility::Inherited,
                    mutability: syn::FieldMutability::None,
                    ident: Some(ident),
                    colon_token: Some(Default::default()),
                    ty,
                });
            }

            return Fields::Named(syn::FieldsNamed {
                brace_token: Default::default(),
                named: fields,
            });
        }

        let mut elems = Punctuated::new();

        for item in &self.items {
            if let Some(item) = item.to_type(is_aloao || self.is_aloao) {

                let item = if let Type::Paren(paren) = item {
                    *paren.elem
                } else if let Type::Tuple(tuple) = item {
                    for elem in tuple.elems {
                        elems.push(Field {
                            attrs: Vec::new(),
                            vis: syn::Visibility::Inherited,
                            mutability: syn::FieldMutability::None,
                            ident: None,
                            colon_token: None,
                            ty: elem,
                        });
                    }


                    continue;
                } else {
                    item
                };


                elems.push(Field {
                    attrs: Vec::new(),
                    vis: syn::Visibility::Inherited,
                    mutability: syn::FieldMutability::None,
                    ident: None,
                    colon_token: None,
                    ty: item,
                });
            }
        }

        if elems.is_empty() {
            return Fields::Unit;
        }

        Fields::Unnamed(FieldsUnnamed {
            paren_token: Default::default(),
            unnamed: elems,
        })
    }

    /// The resolved field types, in order, for every item that contributes a value.
    fn produced_types(&self, is_aloao: bool) -> Vec<Type> {
        self.items
            .iter()
            .filter_map(|item| item.to_type(is_aloao || self.is_aloao))
            .collect()
    }

    /// If this tree should render as a struct/variant with named fields, returns
    /// the field identifiers in order. Returns `None` (use positional fields)
    /// when there are fewer than two value-bearing components, when any
    /// component has no good name, or when a component would need tuple
    /// flattening into multiple unnamed fields.
    pub fn named_field_idents(&self, is_aloao: bool) -> Option<Vec<Ident>> {
        let aloao = is_aloao || self.is_aloao;

        let mut bases = Vec::new();
        for item in &self.items {
            // Items that contribute no value (literals, non-aloao keywords) are
            // matched during parsing but never become fields, so skip them here.
            let Some(ty) = item.to_type(aloao) else {
                continue;
            };
            // A bare tuple field would be flattened into several unnamed fields,
            // which we cannot name; fall back to positional in that case.
            if matches!(ty, Type::Tuple(_) | Type::Paren(_)) {
                return None;
            }
            // A value-bearing component we can't name forces positional fields.
            bases.push(field_base_name(item)?);
        }

        if bases.len() < 2 {
            return None;
        }

        Some(dedupe_field_idents(&bases))
    }
    
    pub fn to_type(&self, is_aloao: bool) -> Option<Type> {
        if self.items.is_empty() {
            return None;
        }

        let mut elems = Punctuated::new();

        for item in &self.items {
            if let Some(ty) = item.to_type(is_aloao || self.is_aloao) {
                elems.push(ty);
            }
        }
        
        if elems.is_empty() {
            return None;
        }

        if elems.len() == 1 {
            Some(elems.into_iter().next().unwrap())
        } else {
            Some(Type::Tuple(syn::TypeTuple {
                paren_token: Default::default(),
                elems,
            }))
        }
    }
}

impl CssItem {
    pub fn to_type(&self, is_aloao: bool) -> Option<Type> {
        // In any-order groups every keyword is independently optional, so a
        // keyword carries exactly one bit of information: present or not. Model
        // that as `bool` rather than `Option<ZeroSizedKeyword>`, which is both
        // nicer to use and drops a pile of empty marker structs.
        if is_aloao {
            if let CssRepr::Keyword(..) = self.repr {
                return Some(parse_quote!(bool));
            }
        }

        let mut ty = self.repr.to_type(is_aloao)?;

        match ty {
            Type::Paren(paren) => {
                ty = *paren.elem;
            }

            Type::Tuple(tuple) if tuple.elems.len() == 1 => {
                ty = tuple.elems.into_iter().next().unwrap();
            }

            _ => {}
        }

        Some(match self.multiplier {
            Multiplier::None => ty,
            Multiplier::Optional => apply_multiplier_internal("Option", ty, None, false),
            Multiplier::ZeroOrMore => apply_multiplier_internal("ZeroOrMore", ty, None, false),

            Multiplier::OneOrMore => apply_multiplier_internal("OneOrMore", ty, None, false),

            Multiplier::Between(l, u) if is_unbounded(u) => {
                // `{0,∞}` / `{1,∞}` are just zero-or-more / one-or-more.
                let wrapper = if l == 0 { "ZeroOrMore" } else { "OneOrMore" };
                apply_multiplier_internal(wrapper, ty, None, false)
            }

            Multiplier::Between(l, u) => {
                apply_multiplier_internal("Between", ty, Some((l, u)), false)
            }

            // `#`, `#{1,}` and `#{0,}` are an unbounded comma-separated list.
            Multiplier::CommaSeparatedRepeat(_, u) if is_unbounded(u) => {
                apply_multiplier_internal("CommaSeparated", ty, None, false)
            }

            Multiplier::CommaSeparatedRepeat(l, u) => {
                apply_multiplier_internal("CommaSeparatedRepeat", ty, Some((l, u)), false)
            }
        })
    }
}

impl CssRepr {
    pub fn to_type(&self, is_aloao: bool) -> Option<Type> {
        Some(match self {
            Self::Function(_, f) => {
                f.to_type(is_aloao)?
            }
            Self::Sub(sub) => Type::Path(syn::TypePath {
                qself: None,
                path: Ident::new(sub, proc_macro2::Span::call_site()).into(),
            }),
            Self::Definition(def) => Type::Path(syn::TypePath {
                qself: None,
                path: Ident::new(&format!("{def}Def"), proc_macro2::Span::call_site()).into(),
            }),
            Self::Lit(_) => return None,
            Self::Group(is_aloao, g) => {
                g.to_type(*is_aloao)?
            }
            Self::Keyword(_, kw_id) => {
                if is_aloao {
                    Type::Path(syn::TypePath {
                        qself: None,
                        path: Ident::new(kw_id, proc_macro2::Span::call_site()).into(),
                    })
                } else {
                    return None
                }
            }
            Self::Tuple(tree) => {
                Type::Tuple(syn::TypeTuple {
                    paren_token: Default::default(),
                    elems: Punctuated::from_iter(tree.items.iter().filter_map(|f| f.to_type(is_aloao))),
                })
            }
        })
    }
}

fn id(name: &str) -> syn::Ident {
    syn::Ident::new(&name, proc_macro2::Span::call_site())
}

/// Derive a human-friendly field-name base from a value-bearing item, or `None`
/// when the item has no natural name (anonymous groups/tuples).
fn field_base_name(item: &CssItem) -> Option<String> {
    let raw = match &item.repr {
        CssRepr::Sub(name) => strip_ty_suffix(name).to_string(),
        CssRepr::Definition(name) => name.clone(),
        CssRepr::Function(name, _) => strip_ty_suffix(name).to_string(),
        CssRepr::Keyword(_, kw_id) => kw_id.clone(),
        CssRepr::Lit(_) | CssRepr::Group(_, _) | CssRepr::Tuple(_) => return None,
    };

    if raw.is_empty() {
        return None;
    }

    Some(raw)
}

/// Strip the synthetic `Def`/`Fn` suffixes so `LengthPercentageDef` becomes a
/// `length_percentage` field rather than `length_percentage_def`.
fn strip_ty_suffix(name: &str) -> &str {
    name.strip_suffix("Def")
        .or_else(|| name.strip_suffix("Fn"))
        .filter(|s| !s.is_empty())
        .unwrap_or(name)
}

/// Convert a base name into a valid, non-keyword snake_case field identifier.
fn field_ident(raw: &str) -> Ident {
    use convert_case::{Case, Casing};

    let mut name = crate::transform_id(raw).to_case(Case::Snake);

    if name.is_empty() || name.starts_with(|c: char| c.is_ascii_digit()) {
        name = format!("_{name}");
    }

    if is_rust_keyword(&name) {
        name.push('_');
    }

    Ident::new(&name, proc_macro2::Span::call_site())
}

/// Dedupe field bases into unique identifiers, suffixing collisions with `_2`, `_3`, …
fn dedupe_field_idents(bases: &[String]) -> Vec<Ident> {
    use std::collections::HashMap;

    let mut seen: HashMap<String, usize> = HashMap::new();
    let mut idents = Vec::with_capacity(bases.len());

    for base in bases {
        let ident = field_ident(base);
        let key = ident.to_string();
        let count = seen.entry(key.clone()).or_insert(0);
        *count += 1;

        if *count == 1 {
            idents.push(ident);
        } else {
            idents.push(Ident::new(
                &format!("{key}_{}", *count),
                proc_macro2::Span::call_site(),
            ));
        }
    }

    idents
}

fn is_rust_keyword(s: &str) -> bool {
    matches!(
        s,
        "as" | "break" | "const" | "continue" | "crate" | "dyn" | "else" | "enum" | "extern"
            | "false" | "fn" | "for" | "if" | "impl" | "in" | "let" | "loop" | "match" | "mod"
            | "move" | "mut" | "pub" | "ref" | "return" | "self" | "Self" | "static" | "struct"
            | "super" | "trait" | "true" | "type" | "unsafe" | "use" | "where" | "while"
            | "async" | "await" | "box" | "dyn_" | "gen"
    )
}

/// CSS uses `u32::MAX` (as a `usize`) to mean "no upper bound" in `{min,}`-style
/// multipliers; detect that so we can collapse to the unbounded wrappers.
pub fn is_unbounded(upper: usize) -> bool {
    upper >= u32::MAX as usize
}

fn apply_multiplier_internal<T: Parse>(
    multi: &str,
    fields: impl ToTokens,
    size: Option<(usize, usize)>,
    paren: bool,
) -> T {
    let multi = Ident::new(multi, proc_macro2::Span::call_site());

    if paren {
        if let Some((lower, upper)) = size {
            let lower = proc_macro2::Literal::usize_unsuffixed(lower);
            let upper = proc_macro2::Literal::usize_unsuffixed(upper);
            syn::parse_quote! {
                (#multi<#lower, #upper, #fields>)
            }
        } else {
            syn::parse_quote! {
                (#multi<#fields>)
            }
        }
    } else {
        if let Some((lower, upper)) = size {
            let lower = proc_macro2::Literal::usize_unsuffixed(lower);
            let upper = proc_macro2::Literal::usize_unsuffixed(upper);
            syn::parse_quote! {
                #multi<#lower, #upper, #fields>
            }
        } else {
            syn::parse_quote! {
                #multi<#fields>
            }
        }
    }
}
