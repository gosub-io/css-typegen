use convert_case::{Case, Casing};
use gosub_css3::stylesheet::CssValue;

pub fn value_to_ident(val: &CssValue) -> String {
    match val {
        CssValue::Unit(val, unit) => {
            format!("{}{}", unit.to_case(Case::Pascal), *val as i32)
        }
        CssValue::String(val) => {
            val.to_case(Case::Pascal)
        }
        CssValue::None => {
            "None".to_string()
        }
        CssValue::Inherit => {
            "Inherit".to_string()
        }
        CssValue::Initial => {
            "Initial".to_string()
        }
        CssValue::Zero => {
            // Match the `Num{n}` convention used for other numeric identifiers
            // (see `ident_str`) so `0 | 1` becomes `Num0 | Num1`, not `Zero | _1`.
            "Num0".to_string()
        }

        _ => unimplemented!()


    }
}
