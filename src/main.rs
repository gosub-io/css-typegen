use convert_case::{Case, Casing};
use css_typegen::component::{generate_component_root_ty};
use css_typegen::{builtins};
use gosub_css3::matcher::property_definitions::{get_css_properties, get_css_values, SyntaxType};
use indexmap::IndexSet;
use proc_macro2::TokenStream;
use syn::__private::ToTokens;
use syn::visit_mut::VisitMut;
use css_typegen::exporter::ExportAll;
use css_typegen::parsers::gen_parser;
use css_typegen::renamer::Renamer;
use css_typegen::overrides::{RENAME_ROOT, RENAME_VARIANT};

fn main() {
    let props = get_css_properties();
    let values = get_css_values();

    let mut items = IndexSet::new();

    for def in props {
        if def.1.syntax.components.is_empty() {
            continue;
        }

        if def.0 == "--*" {
            continue;
        }

        let Some(res) = generate_component_root_ty(&def.1.syntax.components[0], &def.0) else {
            continue;
        };

        for item in res.1 {
            items.insert(item);
        }

        items.insert(res.0);
    }

    for def in values {
        // break;
        if def.1.syntax.components.is_empty() {
            continue;
        }

        let name = if def.0.contains("()") {
            format!("{}Fn", def.0.to_case(Case::Pascal))
        } else {
            format!("{}Def", def.0.to_case(Case::Pascal))
        };

        let Some(mut res) = generate_component_root_ty(&def.1.syntax.components[0], &name) else {
            continue;
        };

        for item in res.1 {
            items.insert(item);
        }

        // if def.1.ty == SyntaxType::Definition {
        //     let name = &format!("{}Def", def.0.to_case(Case::Pascal));
        //     let name = ident(name);
        // 
        //     match &mut res.0 {
        //         StructOrEnum::Struct(s) => {
        //             s.ident = name
        //         }
        //         StructOrEnum::Enum(e) => {
        //             e.ident = name
        //         }
        //     }
        // }

        items.insert(res.0);
    }

    let mut output = builtins::get();

    let mut parsers = TokenStream::new();

    // Distinct CSS definitions can resolve to the same generated type id (many
    // anonymous groups collapse to e.g. `NoneLength`). Emit each id once so the
    // type module and the parser impls stay consistent and free of duplicates.
    let mut seen_ids = std::collections::HashSet::new();

    for item in &items {
        if !seen_ids.insert(item.id.clone()) {
            continue;
        }

        let ty = item.to_type();

        ty.to_tokens(&mut output);

        parsers.extend(gen_parser(&item))
    }

    std::fs::write("out_raw.rs", output.to_string()).unwrap();

    // `finalize` boxes self-referential types (e.g. `color()`) to give them a
    // finite size. This blanket impl lets those `Box<T>` fields be parsed
    // transparently, so the parser never has to know which fields were boxed.
    let box_parser = quote::quote! {
        impl<P: Parse> Parse for Box<P> {
            fn parse<'a, T: TokenStream<'a>>(input: T) -> IResult<Self, T, ParseError> {
                let (value, input) = P::parse(input)?;
                Ok((Box::new(value), input))
            }
        }
    };

    let mut all_parsers = box_parser;
    all_parsers.extend(parsers);

    let mut file: syn::File = syn::parse2(output).unwrap();
    let mut file_parse: syn::File = syn::parse2(all_parsers).unwrap();

    let mut renamer = Renamer::new(RENAME_ROOT, RENAME_VARIANT);
    renamer.visit_file_mut(&mut file);
    // Keep the parser impls' type references in sync with the renamed types.
    renamer.visit_file_mut(&mut file_parse);

    ExportAll.visit_file_mut(&mut file);

    css_typegen::finalize::finalize(&mut file);

    let out = prettyplease::unparse(&file);
    let parse = prettyplease::unparse(&file_parse);

    std::fs::write("out.rs", out).unwrap();
    std::fs::write("out_parse.rs", parse).unwrap();
    
    }
