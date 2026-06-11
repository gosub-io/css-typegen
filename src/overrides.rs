//! Hand-curated name overrides for the generated CSS AST.
//!
//! Most type and variant names are derived automatically from the CSS grammar
//! (see `component::group_ty`). That works well for the vast majority of
//! definitions, but a handful of CSS productions are deeply nested anonymous
//! groups for which no good name can be synthesized — the generator falls back
//! to honest-but-ugly names like `PositionAreaDefGroup0Group0`.
//!
//! Rather than contort the generator to special-case those, we curate better
//! names here. This module is the single, tracked source of truth for those
//! manual fixups: add an entry, regenerate, and the [`Renamer`] rewrites both
//! the type module (`out.rs`) and the parser impls (`out_parse.rs`) in lockstep.
//!
//! [`Renamer`]: crate::renamer::Renamer

/// Renames applied to top-level type definitions (and every reference to them).
///
/// Each entry is `(generated_name, better_name)`. The replacement must be unique
/// — it must not collide with another generated or overridden type name.
pub const RENAME_ROOT: &[(&str, &str)] = &[
    // Anonymous sub-groups the generator could only name positionally.
    ("BgPositionDef", "BgPosition"),
    ("CursorGroup1", "CursorType"),
    ("XLowLowMediumHighXHigh", "VoicePitch"),
    // The body of `<color-interpolation-method>` is an anonymous group choosing a
    // color space; name it for what it is instead of `...DefGroup0`.
    ("ColorInterpolationMethodDefGroup0", "ColorInterpolationColorSpace"),
    // The `text-emphasis-style` shape keywords (`dot | circle | ...`).
    ("DotCircleDoubleCircleTriangleSesame", "EmphasisShape"),
];

/// Renames applied to specific enum variants, keyed by `(enum_name, variant)`.
///
/// `enum_name` is matched *after* [`RENAME_ROOT`] would rename the enum, so use
/// the post-rename enum name here.
pub const RENAME_VARIANT: &[((&str, &str), &str)] = &[
    (("BgPosition", "BgPositionDefGroup1"), "LeftRightTopBottonCenter"),
    (("ColorScheme", "ColorSchemeGroup0"), "LightDark"),
    (("StrokeDashJustify", "StrokeDashJustifyGroup0"), "StretchCompress"),
    (("VoiceRange", "VoiceRangeGroup1"), "PitchFrequency"),
];

// Known remaining offenders that still carry `...GroupN` fallback names and want
// curated replacements once their intended shape is settled. Tracked here so the
// list does not get lost; not yet renamed because a wrong name is worse than an
// honest ugly one:
//
//   * `PositionAreaDef` — six `PositionAreaDefGroup{0,1,2}Group{0,1}` sub-enums.
//   * `AnbDef`          — `AnbDefGroup0`, `AnbDefGroup8Group0`, …
//   * `PositionDefGroup2`, `CalcSumDefGroup0Group0`, `FontVariantGroup0Group0`.
