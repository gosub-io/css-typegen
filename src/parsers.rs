use convert_case::{Case, Casing};
use proc_macro2::{Ident, Span, TokenStream};
use quote::quote;
use crate::repr::{CssRepr, CssTree, CssType, CssTypeRepr};

pub fn gen_parser(ty: &CssType) -> TokenStream {
    let id = Ident::new(&ty.id, Span::call_site());
    
    let parse = gen_parse_repr(&ty);
    
    quote! {
        impl Parse for #id {
            fn parse<'a, T: TokenStream<'a>>(input: T) -> IResult<Self, T, ParseError> {
                #parse
            }
        }
    }
}


fn gen_parse_repr(ty: &CssType) -> TokenStream {
    match &ty.repr {
        CssTypeRepr::Enum(variants) => gen_parse_enum(variants, ty.is_aloao, &ty.id),
        CssTypeRepr::Struct(fields) => gen_parse_struct(fields, ty.is_aloao),
    }
}

fn gen_parse_enum(variants: &[(String, CssTree)], is_aloao: bool, name: &str) -> TokenStream {
    let mut parsers = TokenStream::new();

    let mut parse = TokenStream::new();
    let name = Ident::new(name, Span::call_site());

    for (n, fields) in variants {
        let name_id = Ident::new(n, Span::call_site());

        let fn_name = Ident::new(&format!("parse_{}", n.to_case(Case::Snake)), Span::call_site());

        let aloao = is_aloao | fields.is_aloao;
        let (parse_tree, build) = gen_parse_tree(fields, &mut 0, aloao);

        let variant = build.construct(quote! { #name::#name_id });

        parsers.extend(quote! {
            fn #fn_name<'b, T: TokenStream<'b>>(input: T) -> IResult<#name, T, ParseError> {
                #parse_tree

                Ok((#variant, input))
            }
        });

        parse.extend(quote! {
            #fn_name,
        })
    }


    quote! {
        #parsers

        nom::branch::alt([
            #parse
        ]).parse(input).map_err(|e| ParseError { message: e.to_string() })
    }
}

fn gen_parse_struct(fields: &CssTree, is_aloao: bool) -> TokenStream {
    let (parse, build) = gen_parse_tree(fields, &mut 0, is_aloao | fields.is_aloao);

    let value = build.construct(quote! { Self });

    quote! {
        #parse

        Ok(#value)
    }

}

/// How a struct/variant value should be constructed from the parsed bindings.
enum Build {
    /// No fields: `Self` / `Enum::Variant`.
    Unit,
    /// Tuple fields: `Self(a, b)` / `Enum::Variant(a, b)`.
    Positional(TokenStream),
    /// Named fields: `Self { x: a, y: b }` / `Enum::Variant { x: a, y: b }`.
    Named(TokenStream),
}

impl Build {
    fn construct(&self, path: TokenStream) -> TokenStream {
        match self {
            Build::Unit => path,
            Build::Positional(fields) => quote! { #path(#fields) },
            Build::Named(fields) => quote! { #path { #fields } },
        }
    }
}

fn gen_parse_tree(fields: &CssTree, n: &mut usize, is_aloao: bool) -> (TokenStream, Build) {
    let mut parse = TokenStream::new();
    let mut build = TokenStream::new();

    // Use the same named/positional decision as the type generator so the parser
    // constructs the value with the matching field shape.
    let named = fields.named_field_idents(is_aloao);
    let mut named_iter = named.iter().flatten();
    let mut field_count = 0usize;

    for item in &fields.items {
        let binding = Ident::new(&format!("item_{}", n), Span::call_site());

        match &item.repr {
            CssRepr::Lit(lit) => {
                parse.extend(quote! {
                    let input = parse_lit(input, #lit)?;
                });

                continue;
            }

            // Any-order keyword: a `bool` presence flag. Consumes the keyword if
            // present and binds `true`/`false` to the (named or positional) field.
            CssRepr::Keyword(kw, _) if is_aloao => {
                parse.extend(quote! {
                    let (#binding, input) = parse_optional_keyword(input, #kw)?;
                });

                if let Some(field) = named_iter.next() {
                    build.extend(quote! {
                        #field: #binding,
                    });
                } else {
                    build.extend(quote! {
                        #binding,
                    });
                }

                field_count += 1;
                *n += 1;
                continue;
            }

            CssRepr::Keyword(kw, _) if !is_aloao => {
                parse.extend(quote! {
                    let input = parse_keyword(input, #kw)?;
                });

                continue;
            }

            _ => {}
        }

        // Components that contribute no stored value are matched elsewhere.
        if item.to_type(is_aloao).is_none() {
            continue;
        }

        parse.extend(quote! {
            let (#binding, input) = Parse::parse(input)?;
        });

        if let Some(field) = named_iter.next() {
            build.extend(quote! {
                #field: #binding,
            });
        } else {
            build.extend(quote! {
                #binding,
            });
        }

        field_count += 1;
        *n += 1;
    }

    let build = if field_count == 0 {
        Build::Unit
    } else if named.is_some() {
        Build::Named(build)
    } else {
        Build::Positional(build)
    };

    (parse, build)
}