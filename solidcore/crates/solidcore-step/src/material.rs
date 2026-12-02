//! A deliberately small physical-property encoding from the public ISO 10303-41/-43
//! EXPRESS definitions (STEP Tools `stp_aim/html/t_{material_designation,property_definition,
//! property_definition_representation,measure_representation_item,derived_unit}.html`).
//! The designation and generic `density` property must name the same PRODUCT_DEFINITION.
//! Density is a CONTEXT_DEPENDENT_MEASURE with explicit kg/m³ units, never a colour name.

use std::collections::BTreeMap;

use crate::p21::{Exchange, Param};
use crate::read::R;

/// An explicit physical designation and mass density; association to bodies is the importer's job.
#[derive(Clone, Debug, PartialEq)]
pub struct PhysicalMaterial {
    pub name: String,
    pub density_kg_m3: f64,
}

#[derive(Default)]
struct Candidate {
    name: Option<String>,
    density: Option<R<f64>>,
    ambiguous: bool,
}

fn product(ex: &Exchange, id: u64) -> bool {
    ex.get(id).is_some_and(|e| e.has("PRODUCT_DEFINITION"))
}

/// Product properties in the supported encoding, including refusals rather than guesses.
/// Multiple designations or density items are ambiguous, even when their values agree.
pub fn physical_materials(ex: &Exchange) -> BTreeMap<u64, R<PhysicalMaterial>> {
    let mut candidates: BTreeMap<u64, Candidate> = BTreeMap::new();
    for e in ex.entities.values() {
        if let Some(p) = e.record("MATERIAL_DESIGNATION") {
            let Some(definitions) = p.get(1).and_then(Param::as_list) else { continue };
            let name = p.first().and_then(Param::as_str).unwrap_or_default().trim();
            // Bound copying before following a designation's possibly many definitions.
            let name = if name.chars().take(129).count() <= 128 { name } else { "" };
            for pd in definitions.iter().filter_map(Param::as_ref_id).filter(|id| product(ex, *id)) {
                let candidate = candidates.entry(pd).or_default();
                if candidate.name.is_some() {
                    candidate.ambiguous = true;
                } else {
                    candidate.name = Some(name.into());
                }
            }
        }
        let Some(link) = e.record("PROPERTY_DEFINITION_REPRESENTATION") else { continue };
        let Some(property) = link.first().and_then(Param::as_ref_id).and_then(|id| ex.get(id)).and_then(|e| e.record("PROPERTY_DEFINITION")) else {
            continue;
        };
        if !property.first().and_then(Param::as_str).is_some_and(|n| n.trim().eq_ignore_ascii_case("density")) {
            continue;
        }
        let Some(pd) = property.get(2).and_then(Param::as_ref_id).filter(|id| product(ex, *id)) else { continue };
        let candidate = candidates.entry(pd).or_default();
        let items = link
            .get(1)
            .and_then(Param::as_ref_id)
            .and_then(|id| ex.get(id))
            .and_then(|e| e.record("REPRESENTATION"))
            .and_then(|p| p.get(1))
            .and_then(Param::as_list);
        let value = match items.filter(|items| items.len() == 1).and_then(|items| items.first()) {
            Some(item) => density(ex, item).ok_or_else(|| "density requires a positive finite measure in explicit kg/m³ units".into()),
            None => Err("density requires exactly one supported representation item".into()),
        };
        if candidate.density.is_some() {
            candidate.ambiguous = true;
        } else {
            candidate.density = Some(value);
        }
    }
    candidates
        .into_iter()
        .map(|(pd, c)| {
            let result = (|| {
                if c.ambiguous || c.name.is_none() || c.density.is_none() {
                    return Err("physical material requires exactly one designation and one density item on the product".into());
                }
                let name = c.name.ok_or("physical material has no designation")?;
                if name.is_empty() || name.chars().count() > 128 || name.chars().any(char::is_control) {
                    return Err("physical material designation must contain 1–128 characters without controls".into());
                }
                let density_kg_m3 = c.density.ok_or("physical material has no density")??;
                Ok(PhysicalMaterial { name, density_kg_m3 })
            })();
            (pd, result)
        })
        .collect()
}

fn number(p: &Param) -> Option<f64> {
    match p {
        Param::Int(_) | Param::Real(_) => p.as_f64(),
        _ => None,
    }
}

fn density(ex: &Exchange, item: &Param) -> Option<f64> {
    let p = ex.get(item.as_ref_id()?)?.record("MEASURE_REPRESENTATION_ITEM")?;
    if p.len() != 3 {
        return None;
    }
    if !p.first()?.as_str()?.trim().eq_ignore_ascii_case("density") {
        return None;
    }
    let Param::Typed(kind, values) = p.get(1)? else { return None };
    if kind != "CONTEXT_DEPENDENT_MEASURE" || values.len() != 1 {
        return None;
    }
    let value = number(values.first()?)?;
    if !value.is_finite() || value <= 0.0 || !kg_per_cubic_metre(ex, p.get(2)?.as_ref_id()?) {
        return None;
    }
    Some(value)
}

/// Strict unit recognition: the geometry reader's fallback-to-mm policy is unsafe for mass.
/// Accept exactly kilogram^1 * metre^-3. Other valid unit encodings remain unsupported.
fn kg_per_cubic_metre(ex: &Exchange, id: u64) -> bool {
    let Some(elements) = ex.get(id).and_then(|e| e.record("DERIVED_UNIT")).and_then(|p| p.first()).and_then(Param::as_list) else { return false };
    if elements.len() != 2 {
        return false;
    }
    let (mut mass, mut length) = (false, false);
    for element in elements {
        let Some(p) = element.as_ref_id().and_then(|id| ex.get(id)).and_then(|e| e.record("DERIVED_UNIT_ELEMENT")) else { return false };
        let Some(unit) = p.first().and_then(Param::as_ref_id).and_then(|id| ex.get(id)) else { return false };
        if p.len() != 2 || unit.records.len() != 3 || unit.record("NAMED_UNIT") != Some(&[Param::Derived][..]) {
            return false;
        }
        let Some(si) = unit.record("SI_UNIT").filter(|p| p.len() == 2) else { return false };
        let exponent = p.get(1).and_then(number);
        match (si.first(), si.get(1).and_then(Param::as_enum)) {
            (Some(Param::Enum(prefix)), Some("GRAM"))
                if prefix == "KILO" && unit.record("MASS_UNIT") == Some(&[][..]) && exponent == Some(1.0) && !mass =>
            {
                mass = true
            }
            (Some(Param::Null), Some("METRE")) if unit.record("LENGTH_UNIT") == Some(&[][..]) && exponent == Some(-3.0) && !length => length = true,
            _ => return false,
        }
    }
    mass && length
}

#[cfg(test)]
mod tests {
    use super::*;

    fn fixture() -> String {
        "ISO-10303-21;HEADER;FILE_SCHEMA(('AP242_MANAGED_MODEL_BASED_3D_ENGINEERING_MIM_LF'));ENDSEC;DATA;
         #1=PRODUCT_DEFINITION('design','',#20,#21);
         #2=MATERIAL_DESIGNATION('Synthetic alloy',(#1));
         #3=PROPERTY_DEFINITION('density','mass density',#1);
         #4=(MASS_UNIT()NAMED_UNIT(*)SI_UNIT(.KILO.,.GRAM.));
         #5=(LENGTH_UNIT()NAMED_UNIT(*)SI_UNIT($,.METRE.));
         #6=DERIVED_UNIT_ELEMENT(#4,1.0);
         #7=DERIVED_UNIT_ELEMENT(#5,-3.0);
         #8=DERIVED_UNIT((#6,#7));
         #9=MEASURE_REPRESENTATION_ITEM('density',CONTEXT_DEPENDENT_MEASURE(2468.0),#8);
         #10=REPRESENTATION_CONTEXT('material properties','');
         #11=REPRESENTATION('material properties',(#9),#10);
         #12=PROPERTY_DEFINITION_REPRESENTATION(#3,#11);
         ENDSEC;END-ISO-10303-21;"
            .into()
    }

    fn read(text: &str) -> R<PhysicalMaterial> {
        physical_materials(&crate::p21::parse(text).unwrap()).remove(&1).unwrap()
    }

    #[test]
    fn physical_density_uses_explicit_units_and_arbitrary_designations_and_values() {
        assert_eq!(read(&fixture()).unwrap(), PhysicalMaterial { name: "Synthetic alloy".into(), density_kg_m3: 2468.0 });
        // Not the property of a different definition, and never read from appearance records.
        let ex = crate::p21::parse(&fixture().replace("'mass density',#1", "'mass density',#99")).unwrap();
        assert!(physical_materials(&ex).get(&1).unwrap().is_err());
    }

    #[test]
    fn physical_density_refuses_invalid_or_unsupported_units_and_values() {
        for (from, to) in [
            ("#5,-3.0", "#5,-2.0"),
            ("#5,-3.0", "#5,LENGTH_MEASURE(-3.0)"),
            ("NAMED_UNIT(*)", "NAMED_UNIT($)"),
            ("MASS_UNIT()", "MASS_UNIT(3.0)"),
            ("#4,1.0", "#4,-1.0"),
            ("SI_UNIT(.KILO.,.GRAM.)", "SI_UNIT($,.GRAM.)"),
            ("SI_UNIT($,.METRE.)", "SI_UNIT(.MILLI.,.METRE.)"),
            ("LENGTH_UNIT()", "PLANE_ANGLE_UNIT()"),
            ("DERIVED_UNIT((#6,#7))", "DERIVED_UNIT((#6,#6))"),
            ("DERIVED_UNIT((#6,#7))", "DERIVED_UNIT((#6))"),
            ("CONTEXT_DEPENDENT_MEASURE(2468.0)", "CONTEXT_DEPENDENT_MEASURE(0.0)"),
            ("CONTEXT_DEPENDENT_MEASURE(2468.0)", "CONTEXT_DEPENDENT_MEASURE(-1.0)"),
            ("CONTEXT_DEPENDENT_MEASURE(2468.0)", "LENGTH_MEASURE(2468.0)"),
            ("CONTEXT_DEPENDENT_MEASURE(2468.0)", "CONTEXT_DEPENDENT_MEASURE(LENGTH_MEASURE(2468.0))"),
        ] {
            assert!(read(&fixture().replace(from, to)).is_err(), "{from} -> {to}");
        }
    }

    #[test]
    fn physical_density_refuses_multiple_designations_or_density_items() {
        assert!(read(&fixture().replace("#3=", "#99=MATERIAL_DESIGNATION('Another',(#1));#3=")).is_err());
        assert!(read(&fixture().replace("(#9),#10", "(#9,#9),#10")).is_err());
        assert!(read(&fixture().replace("#2=MATERIAL_DESIGNATION('Synthetic alloy',(#1));", "")).is_err());
    }
}
