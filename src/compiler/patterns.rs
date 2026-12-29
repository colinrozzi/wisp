use super::*;
use std::fmt;

// Patterns inside patterns: what `match` means where a part of a pattern is a pattern
// itself, or the value is a record. `match_arms` gives both back-ends the arms in the
// order they are tried: as written, then `_`. A match of names only takes the older path
// through the checker and codegen, which this one agrees with.
//
// Wisp's are the same (wisp/interpreter/patterns.wisp), but it finds at run time what is
// refused here: a pattern that can't match, or a value no arm is for.

/// A part of a `match` pattern: a name, which binds what is there (`_` binds nothing: it is
/// kept as a name no program can write, see `parse_pattern`), or a pattern it has to
/// match.
#[derive(Debug, Clone)]
pub enum MatchPattern {
    Name(String),
    Case {
        name: String,
        parts: Vec<MatchPattern>,
    },
}

impl MatchPattern {
    /// The names it binds, in the order they are written, whatever their depth.
    pub(crate) fn names(&self, out: &mut Vec<String>) {
        match self {
            MatchPattern::Name(n) => out.push(n.clone()),
            MatchPattern::Case { parts, .. } => parts.iter().for_each(|p| p.names(out)),
        }
    }
}

/// A name as it was written, without the scopes a macro's has or the number a `_` has.
pub(crate) fn written(name: &str) -> &str {
    if name.starts_with("_ ") {
        return "_";
    }
    name.split("__hyg").next().unwrap_or(name)
}

fn show(f: &mut fmt::Formatter<'_>, name: &str, parts: &[impl fmt::Display]) -> fmt::Result {
    write!(f, "({}", written(name))?;
    parts.iter().try_for_each(|p| write!(f, " {p}"))?;
    write!(f, ")")
}

impl fmt::Display for MatchPattern {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            MatchPattern::Name(n) => write!(f, "{}", written(n)),
            MatchPattern::Case { name, parts } => show(f, name, parts),
        }
    }
}

impl MatchArm {
    pub(crate) fn is_wildcard(&self) -> bool {
        self.case_name == "_"
    }

    fn is_nested(&self) -> bool {
        let nested = |p: &MatchPattern| matches!(p, MatchPattern::Case { .. });
        self.parts.iter().any(nested)
    }

    /// The name bound twice, if one is.
    pub(crate) fn duplicate(&self) -> Option<&str> {
        let names = &self.bindings;
        let repeated = |i: &usize| names[..*i].contains(&names[*i]);
        (1..names.len()).find(repeated).map(|i| written(&names[i]))
    }
}

/// The arm's pattern, as source.
impl fmt::Display for MatchArm {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        show(f, &self.case_name, &self.parts)
    }
}

/// Whether a match on a value of type `ty` is this file's: the value is a record, or an arm
/// has a pattern inside its pattern.
pub(crate) fn matches_nested(cases: &[MatchArm], ty: &Type) -> bool {
    matches!(ty, Type::Record(_)) || cases.iter().any(MatchArm::is_nested)
}

/// One way a value of some type can be: what a pattern names, and what its parts are for.
pub(crate) struct Shape {
    pub(crate) name: String,
    pub(crate) fields: Vec<(Type, Multiplicity)>,
}

/// The shapes a value of type `ty` can have, by its tag in memory; a record has one, named
/// after it, and no tag. `None` if no pattern matches such a value.
pub(crate) fn shapes(
    ty: &Type,
    records: &HashMap<String, RecordDef>,
    variants: &HashMap<String, VariantDef>,
) -> Option<Vec<Shape>> {
    let shape = |name: &str, fields: Vec<(Type, Multiplicity)>| Shape {
        name: name.to_string(),
        fields: fields
            .into_iter()
            .map(|(t, m)| {
                let m = stronger(m, type_mult(&t));
                (t, m)
            })
            .collect(),
    };
    let one = |t: &Type| vec![(t.clone(), Multiplicity::Un)];
    Some(match ty {
        Type::Option(t) => vec![shape("none", vec![]), shape("some", one(t))],
        Type::Result(o, e) => vec![shape("ok", one(o)), shape("err", one(e))],
        Type::Variant(v) => variants
            .get(v)?
            .cases
            .iter()
            .map(|c| {
                let payload = c.payload.iter().cloned();
                shape(
                    &c.name,
                    payload.zip(c.payload_mult.iter().copied()).collect(),
                )
            })
            .collect(),
        Type::Record(r) => {
            let fields = records.get(r)?.fields.iter();
            let fields = fields.map(|f| (f.ty.clone(), Multiplicity::Un));
            vec![shape(r, fields.collect())]
        }
        _ => return None,
    })
}

/// A name a pattern binds, with its type and multiplicity.
pub(crate) type Bound = (String, Type, Multiplicity);

/// What `arm` binds when it matches a value of type `ty`, in the order of its `bindings`.
/// An error if it can't match one.
pub(crate) fn bound(
    arm: &MatchArm,
    ty: &Type,
    records: &HashMap<String, RecordDef>,
    variants: &HashMap<String, VariantDef>,
) -> Result<Vec<Bound>> {
    fn walk(
        shown: &dyn fmt::Display,
        name: &str,
        parts: &[MatchPattern],
        ty: &Type,
        records: &HashMap<String, RecordDef>,
        variants: &HashMap<String, VariantDef>,
        out: &mut Vec<Bound>,
    ) -> Result<()> {
        let Some(shapes) = shapes(ty, records, variants) else {
            bail!("the pattern {shown} can't match a value of type {ty:?}");
        };
        let Some(shape) = shapes.into_iter().find(|s| s.name == name) else {
            match ty {
                Type::Record(r) => {
                    bail!("record '{r}' is not matched by the pattern {shown}")
                }
                Type::Variant(v) => bail!("variant '{v}' has no case '{name}': {shown}"),
                Type::Option(_) => bail!("option has no case '{name}': {shown}"),
                _ => bail!("result has no case '{name}': {shown}"),
            }
        };
        if shape.fields.len() != parts.len() {
            bail!(
                "pattern '{name}' expects {} parts but {} were provided: {shown}",
                shape.fields.len(),
                parts.len()
            );
        }
        for (part, (ty, mult)) in parts.iter().zip(shape.fields) {
            match part {
                MatchPattern::Name(n) => out.push((n.clone(), ty, mult)),
                MatchPattern::Case { name, parts } => {
                    walk(part, name, parts, &ty, records, variants, out)?
                }
            }
        }
        Ok(())
    }
    let mut out = Vec::new();
    if !arm.is_wildcard() {
        let (name, parts) = (&arm.case_name, &arm.parts);
        walk(arm, name, parts, ty, records, variants, &mut out)?;
    }
    Ok(out)
}

/// Values no arm matches, as a pattern for them.
#[derive(Clone)]
enum Unmatched {
    Any,
    Case(String, Vec<Unmatched>),
}

impl fmt::Display for Unmatched {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Unmatched::Any => write!(f, "_"),
            Unmatched::Case(name, parts) => show(f, name, parts),
        }
    }
}

/// Refuse a match that leaves a value without an arm, or whose `_` would drop a linear one.
/// The arms' patterns can match values of type `ty` (`bound`).
pub(crate) fn check_covered(
    cases: &[MatchArm],
    ty: &Type,
    records: &HashMap<String, RecordDef>,
    variants: &HashMap<String, VariantDef>,
) -> Result<()> {
    let named = cases.iter().filter(|a| !a.is_wildcard());
    let patterns: Vec<MatchPattern> = named
        .map(|a| MatchPattern::Case {
            name: a.case_name.clone(),
            parts: a.parts.clone(),
        })
        .collect();
    let rows: Vec<Vec<&MatchPattern>> = patterns.iter().map(|p| vec![p]).collect();
    let mult = type_mult(ty);
    let wild = cases.iter().any(MatchArm::is_wildcard);
    if wild && mult != Multiplicity::Lin {
        return Ok(());
    }
    let types = [(ty.clone(), mult)];
    if let Some(left) = unmatched(&rows, &types, wild, records, variants) {
        if wild {
            bail!(
                "match: '_' covers {}, which holds a linear value that would be dropped; match it by name and use it",
                left[0]
            );
        }
        bail!("non-exhaustive match: missing {}", left[0]);
    }
    Ok(())
}

/// Values of `types`, side by side, that none of `rows` matches. With `linear`, only ones
/// with something linear in a place the rows never look into.
fn unmatched(
    rows: &[Vec<&MatchPattern>],
    types: &[(Type, Multiplicity)],
    linear: bool,
    records: &HashMap<String, RecordDef>,
    variants: &HashMap<String, VariantDef>,
) -> Option<Vec<Unmatched>> {
    let is_linear = |(_, m): &(Type, Multiplicity)| *m == Multiplicity::Lin;
    if rows.is_empty() {
        let found = !linear || types.iter().any(is_linear);
        return found.then(|| vec![Unmatched::Any; types.len()]);
    }
    let (first, rest) = types.split_first()?;
    if rows.iter().all(|r| matches!(r[0], MatchPattern::Name(_))) {
        let rows: Vec<_> = rows.iter().map(|r| r[1..].to_vec()).collect();
        let linear = linear && !is_linear(first);
        let mut left = unmatched(&rows, rest, linear, records, variants)?;
        left.insert(0, Unmatched::Any);
        return Some(left);
    }
    let any = MatchPattern::Name("_".to_string());
    shapes(&first.0, records, variants)?
        .into_iter()
        .find_map(|shape| {
            let arity = shape.fields.len();
            let opened: Vec<Vec<&MatchPattern>> = rows
                .iter()
                .filter_map(|row| {
                    let mut parts: Vec<&MatchPattern> = match row[0] {
                        MatchPattern::Name(_) => vec![&any; arity],
                        MatchPattern::Case { name, parts } if *name == shape.name => {
                            parts.iter().collect()
                        }
                        MatchPattern::Case { .. } => return None,
                    };
                    parts.extend(&row[1..]);
                    Some(parts)
                })
                .collect();
            let types = [&shape.fields, rest].concat();
            let mut left = unmatched(&opened, &types, linear, records, variants)?;
            let after = left.split_off(arity);
            let mut whole = vec![Unmatched::Case(shape.name, left)];
            whole.extend(after);
            Some(whole)
        })
}
