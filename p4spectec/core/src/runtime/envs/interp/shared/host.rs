//! Host type definitions of extern types
//!
//! A host registers its `HostTypDef`s through `Extern::host_typdefs`;
//! `HTDEnv` indexes them by the extern type each defines.

use std::{collections::BTreeMap, fmt};

use crate::lang::{
    common::Name,
    data::value::{ValueError, host::HostTyp},
};

/// Extern type names, by module, to the host's definitions of them.
pub struct HTDEnv(BTreeMap<&'static str, BTreeMap<&'static str, HostTyp>>);

impl HTDEnv {
    /// Indexes the host's type definitions, rejecting a repeated name.
    pub fn new(typdefs: Vec<HostTyp>) -> Result<Self, ValueError> {
        let mut entries: BTreeMap<_, BTreeMap<_, _>> = BTreeMap::new();
        for typdef in typdefs {
            let (module, name) = (typdef.module(), typdef.name());
            if entries
                .entry(module)
                .or_default()
                .insert(name, typdef)
                .is_some()
            {
                let name = format!("{module}#{name}");
                return Err(ValueError::HostTypDefRepeated { name });
            }
        }
        Ok(Self(entries))
    }

    /// Whether the host defines the extern type `name`.
    pub fn contains(&self, name: &Name) -> bool {
        self.find(name).is_some()
    }

    /// Finds the host's definition of the extern type `name`, if any.
    pub fn find(&self, name: &Name) -> Option<HostTyp> {
        // Extern types are global, so only qualified names reach one
        let Name::Qualified(qid) = name else {
            return None;
        };
        self.0
            .get(qid.module.node.as_ref())?
            .get(qid.id.node.as_ref())
            .copied()
    }
}

impl fmt::Debug for HTDEnv {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let names = self.0.iter().flat_map(|(module, typdefs)| {
            typdefs.keys().map(move |name| format!("{module}#{name}"))
        });
        f.debug_set().entries(names).finish()
    }
}
