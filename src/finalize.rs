use proc_macro2::Span;
use std::collections::{HashMap, HashSet};
use syn::__private::ToTokens;
use syn::visit_mut::{self, VisitMut};
use syn::{File, Ident, Item};

/// Types provided by the standard library or by the multiplier wrappers in
/// `builtins`. These are always in scope and must never be stubbed.
const KNOWN_TYPES: &[&str] = &[
    "Option",
    "Vec",
    "Box",
    "String",
    "ZeroOrMore",
    "OneOrMore",
    "CommaSeparated",
    "Between",
    "CommaSeparatedRepeat",
    // The generic parameter of the wrapper types above.
    "T",
    // Rust primitives (e.g. the `usize` in `const L: usize`).
    "usize",
    "isize",
    "u8",
    "u16",
    "u32",
    "u64",
    "u128",
    "i8",
    "i16",
    "i32",
    "i64",
    "i128",
    "f32",
    "f64",
    "bool",
    "char",
    "str",
];

/// Tidy the generated type module so it is internally consistent and compiles:
///   1. drop exact-duplicate definitions and rename name-collisions, and
///   2. emit `type X = ();` placeholders for any primitive referenced but never
///      defined (e.g. `<url>`), so there are no dangling type references.
/// Type constructors that place their contents behind an indirection, so a
/// reference through them does not contribute to a type's inline size and
/// therefore cannot create an infinitely-sized type.
const HEAP_WRAPPERS: &[&str] = &[
    "Vec",
    "Box",
    "ZeroOrMore",
    "OneOrMore",
    "CommaSeparated",
    "Between",
    "CommaSeparatedRepeat",
];

pub fn finalize(file: &mut File) {
    dedup_items(file);
    break_recursion(file);
    stub_undefined(file);
}

fn item_ident(item: &Item) -> Option<String> {
    Some(match item {
        Item::Struct(s) => s.ident.to_string(),
        Item::Enum(e) => e.ident.to_string(),
        Item::Type(t) => t.ident.to_string(),
        _ => return None,
    })
}

fn set_item_ident(item: &mut Item, name: &str) {
    let id = Ident::new(name, Span::call_site());
    match item {
        Item::Struct(s) => s.ident = id,
        Item::Enum(e) => e.ident = id,
        Item::Type(t) => t.ident = id,
        _ => {}
    }
}

/// The CSS spec yields several structurally identical anonymous groups (e.g. an
/// `enum NoneLength { None, Length(..) }` reached from many properties) as well
/// as a few genuine name-collisions. Drop the exact duplicates and disambiguate
/// the rest with a numeric suffix so every type name is unique.
fn dedup_items(file: &mut File) {
    let mut seen: HashMap<String, String> = HashMap::new();
    let mut counts: HashMap<String, usize> = HashMap::new();
    let mut kept = Vec::with_capacity(file.items.len());

    for mut item in std::mem::take(&mut file.items) {
        let Some(name) = item_ident(&item) else {
            kept.push(item);
            continue;
        };

        let tokens = item.to_token_stream().to_string();

        match seen.get(&name) {
            None => {
                seen.insert(name.clone(), tokens);
                kept.push(item);
            }
            Some(prev) if *prev == tokens => {
                // Exact duplicate definition — drop it.
            }
            Some(_) => {
                // Same name, different body: keep it but rename so it is unique.
                let n = counts.entry(name.clone()).or_insert(1);
                *n += 1;
                set_item_ident(&mut item, &format!("{name}{n}"));
                kept.push(item);
            }
        }
    }

    file.items = kept;
}

/// CSS grammars like `color()` and `calc-size()` are self-referential, which
/// produces Rust types of infinite inline size. Detect every cycle (via the
/// strongly-connected components of the inline-containment graph) and `Box` the
/// references that close them, so the generated types have a finite size.
fn break_recursion(file: &mut File) {
    let defined: HashSet<String> = file.items.iter().filter_map(item_ident).collect();

    // Build the inline-containment graph (edges that count toward type size).
    let mut graph: HashMap<String, HashSet<String>> = HashMap::new();
    for item in &file.items {
        let Some(name) = item_ident(item) else { continue };
        let mut targets = HashSet::new();
        for ty in item_field_types(item) {
            collect_inline_refs(&ty, false, &defined, &mut targets);
        }
        graph.insert(name, targets);
    }

    // For each non-trivial strongly-connected component, box references that
    // stay within the component (every such edge is part of a cycle).
    let sccs = strongly_connected_components(&graph);
    let mut to_box: HashMap<String, HashSet<String>> = HashMap::new();
    for scc in sccs {
        let is_cycle = scc.len() > 1 || graph.get(&scc[0]).is_some_and(|t| t.contains(&scc[0]));
        if !is_cycle {
            continue;
        }
        let members: HashSet<String> = scc.iter().cloned().collect();
        for member in &scc {
            let intra: HashSet<String> = graph[member].intersection(&members).cloned().collect();
            if !intra.is_empty() {
                to_box.insert(member.clone(), intra);
            }
        }
    }

    if to_box.is_empty() {
        return;
    }

    for item in &mut file.items {
        let Some(name) = item_ident(item) else { continue };
        let Some(targets) = to_box.get(&name) else { continue };
        for ty in item_field_types_mut(item) {
            box_refs(ty, false, targets);
        }
    }
}

/// Collect references that contribute to inline size: descend through `Option`
/// and tuples, but stop at heap wrappers (whose contents are out-of-line).
fn collect_inline_refs(ty: &syn::Type, under_heap: bool, defined: &HashSet<String>, out: &mut HashSet<String>) {
    match ty {
        syn::Type::Path(tp) => {
            let Some(seg) = tp.path.segments.last() else { return };
            let name = seg.ident.to_string();

            if !under_heap && defined.contains(&name) {
                out.insert(name.clone());
            }

            let child_heap = under_heap || HEAP_WRAPPERS.contains(&name.as_str());
            if let syn::PathArguments::AngleBracketed(args) = &seg.arguments {
                for arg in &args.args {
                    if let syn::GenericArgument::Type(inner) = arg {
                        collect_inline_refs(inner, child_heap, defined, out);
                    }
                }
            }
        }
        syn::Type::Tuple(t) => t.elems.iter().for_each(|e| collect_inline_refs(e, under_heap, defined, out)),
        syn::Type::Paren(p) => collect_inline_refs(&p.elem, under_heap, defined, out),
        _ => {}
    }
}

/// Wrap inline references to `targets` in `Box<..>`, mirroring `collect_inline_refs`.
fn box_refs(ty: &mut syn::Type, under_heap: bool, targets: &HashSet<String>) {
    match ty {
        syn::Type::Path(tp) => {
            let Some(seg) = tp.path.segments.last_mut() else { return };
            let name = seg.ident.to_string();

            if !under_heap && targets.contains(&name) {
                let inner = ty.clone();
                *ty = syn::parse_quote!(Box<#inner>);
                return;
            }

            let child_heap = under_heap || HEAP_WRAPPERS.contains(&name.as_str());
            if let syn::PathArguments::AngleBracketed(args) = &mut seg.arguments {
                for arg in &mut args.args {
                    if let syn::GenericArgument::Type(inner) = arg {
                        box_refs(inner, child_heap, targets);
                    }
                }
            }
        }
        syn::Type::Tuple(t) => t.elems.iter_mut().for_each(|e| box_refs(e, under_heap, targets)),
        syn::Type::Paren(p) => box_refs(&mut p.elem, under_heap, targets),
        _ => {}
    }
}

fn item_field_types(item: &Item) -> Vec<syn::Type> {
    let mut out = Vec::new();
    match item {
        Item::Struct(s) => out.extend(s.fields.iter().map(|f| f.ty.clone())),
        Item::Enum(e) => {
            for v in &e.variants {
                out.extend(v.fields.iter().map(|f| f.ty.clone()));
            }
        }
        _ => {}
    }
    out
}

fn item_field_types_mut(item: &mut Item) -> Vec<&mut syn::Type> {
    let mut out = Vec::new();
    match item {
        Item::Struct(s) => out.extend(s.fields.iter_mut().map(|f| &mut f.ty)),
        Item::Enum(e) => {
            for v in &mut e.variants {
                out.extend(v.fields.iter_mut().map(|f| &mut f.ty));
            }
        }
        _ => {}
    }
    out
}

/// Tarjan's strongly-connected-components algorithm over the containment graph.
fn strongly_connected_components(graph: &HashMap<String, HashSet<String>>) -> Vec<Vec<String>> {
    struct State<'a> {
        graph: &'a HashMap<String, HashSet<String>>,
        index: HashMap<String, usize>,
        low: HashMap<String, usize>,
        on_stack: HashSet<String>,
        stack: Vec<String>,
        next: usize,
        out: Vec<Vec<String>>,
    }

    fn strong_connect(state: &mut State, v: &str) {
        state.index.insert(v.to_string(), state.next);
        state.low.insert(v.to_string(), state.next);
        state.next += 1;
        state.stack.push(v.to_string());
        state.on_stack.insert(v.to_string());

        if let Some(neighbours) = state.graph.get(v) {
            for w in neighbours {
                if !state.index.contains_key(w) {
                    strong_connect(state, w);
                    let low_w = state.low[w];
                    let low_v = state.low.get_mut(v).unwrap();
                    *low_v = (*low_v).min(low_w);
                } else if state.on_stack.contains(w) {
                    let idx_w = state.index[w];
                    let low_v = state.low.get_mut(v).unwrap();
                    *low_v = (*low_v).min(idx_w);
                }
            }
        }

        if state.low[v] == state.index[v] {
            let mut component = Vec::new();
            while let Some(w) = state.stack.pop() {
                state.on_stack.remove(&w);
                let done = w == v;
                component.push(w);
                if done {
                    break;
                }
            }
            state.out.push(component);
        }
    }

    let mut state = State {
        graph,
        index: HashMap::new(),
        low: HashMap::new(),
        on_stack: HashSet::new(),
        stack: Vec::new(),
        next: 0,
        out: Vec::new(),
    };

    let mut nodes: Vec<&String> = graph.keys().collect();
    nodes.sort();
    for v in nodes {
        if !state.index.contains_key(v) {
            strong_connect(&mut state, v);
        }
    }

    state.out
}

#[derive(Default)]
struct RefCollector {
    refs: HashSet<String>,
}

impl VisitMut for RefCollector {
    fn visit_type_path_mut(&mut self, tp: &mut syn::TypePath) {
        if let Some(seg) = tp.path.segments.last() {
            self.refs.insert(seg.ident.to_string());
        }
        visit_mut::visit_type_path_mut(self, tp);
    }
}

fn stub_undefined(file: &mut File) {
    let defined: HashSet<String> = file.items.iter().filter_map(item_ident).collect();

    let mut collector = RefCollector::default();
    collector.visit_file_mut(file);

    let mut missing: Vec<String> = collector
        .refs
        .into_iter()
        .filter(|r| {
            !defined.contains(r)
                && !KNOWN_TYPES.contains(&r.as_str())
                // Skip single-letter generic parameters.
                && !(r.len() == 1 && r.starts_with(|c: char| c.is_ascii_uppercase()))
        })
        .collect();
    missing.sort();

    for name in missing {
        let id = Ident::new(&name, Span::call_site());
        file.items.push(syn::parse_quote! {
            /// Placeholder for a CSS primitive value type that is not yet modelled.
            pub type #id = ();
        });
    }
}
