//! An index of string fields by value, so that `find` doesn't have to scan every edict.
//!
//! Only fields that `find` has searched are indexed, and the index is built the first time a field
//! is searched. After that it's kept up to date lazily: spawning an entity or storing a string in
//! one of its fields marks its edict as pending, and pending edicts are re-read before the next
//! search. Freeing an edict removes it straight away.
//!
//! The results are the same as `PF_Find`'s, in the same order: the first edict after the start
//! whose field has the value. As a safety net, each result is checked against the entity's actual
//! field, and the field's index is rebuilt if they differ.

use std::{collections::BTreeSet, ops::Bound};

use bevy::prelude::*;
use hashbrown::HashMap;

/// See the [module documentation](self).
#[derive(Debug, Default)]
pub struct StringFieldIndex {
    /// By field (the index of its handle).
    fields: HashMap<u32, FieldIndex>,
    /// Edicts whose indexed fields may have changed since they were last read.
    pending: Vec<u16>,
}

#[derive(Debug, Default)]
struct FieldIndex {
    /// The edicts with each value, in edict order.
    by_value: HashMap<Box<[u8]>, BTreeSet<u16>>,
    /// The value that each edict is indexed under.
    by_edict: HashMap<u16, Box<[u8]>>,
}

impl FieldIndex {
    fn remove(&mut self, edict: u16) {
        let Some(value) = self.by_edict.remove(&edict) else {
            return;
        };
        if let Some(edicts) = self.by_value.get_mut(&value) {
            edicts.remove(&edict);
            if edicts.is_empty() {
                self.by_value.remove(&value);
            }
        }
    }

    /// Indexes `edict` under `value` (or not at all, for `None`).
    fn set(&mut self, edict: u16, value: Option<Box<[u8]>>) {
        if self.by_edict.get(&edict) == value.as_ref() {
            return;
        }
        self.remove(edict);
        if let Some(value) = value {
            self.by_value.entry_ref(&*value).or_default().insert(edict);
            self.by_edict.insert(edict, value);
        }
    }

    fn first_after(&self, value: &[u8], after: u16) -> Option<u16> {
        let edicts = self.by_value.get(value)?;
        edicts.range((Bound::Excluded(after), Bound::Unbounded)).next().copied()
    }
}

impl StringFieldIndex {
    /// Marks `edict` as possibly changed: it was allocated, or one of its string fields was set.
    pub fn mark(&mut self, edict: u16) {
        if !self.fields.is_empty() {
            self.pending.push(edict);
        }
    }

    /// Removes `edict`, which was freed.
    pub fn remove(&mut self, edict: u16) {
        for index in self.fields.values_mut() {
            index.remove(edict);
        }
    }

    /// The first edict after `after` whose string field `field` is `value`.
    ///
    /// `edicts` lists the allocated edicts in order, `entity` gives the entity of an edict, and
    /// `read` reads a string field of an entity (`None` if it has no such string).
    pub fn find(
        &mut self,
        field: u32,
        after: u16,
        value: &[u8],
        edicts: impl Fn() -> Vec<(u16, Entity)>,
        entity: impl Fn(u16) -> Option<Entity>,
        read: impl Fn(u32, Entity) -> Option<Box<[u8]>>,
    ) -> Option<(u16, Entity)> {
        if !self.fields.contains_key(&field) {
            self.build(field, &edicts(), &read);
        }
        self.apply_pending(&entity, &read);

        let found = self.fields[&field].first_after(value, after)?;
        let found_entity = entity(found);
        match found_entity {
            Some(e) if read(field, e).as_deref() == Some(value) => Some((found, e)),
            _ => {
                // Something changed the field without marking it. Start again from scratch.
                warn!("The `find` index of field #{field} was stale; rebuilding it");
                self.build(field, &edicts(), &read);
                let found = self.fields[&field].first_after(value, after)?;
                entity(found).map(|e| (found, e))
            }
        }
    }

    fn build(
        &mut self,
        field: u32,
        edicts: &[(u16, Entity)],
        read: &impl Fn(u32, Entity) -> Option<Box<[u8]>>,
    ) {
        let mut index = FieldIndex::default();
        for &(edict, entity) in edicts {
            index.set(edict, read(field, entity));
        }
        self.fields.insert(field, index);
    }

    fn apply_pending(
        &mut self,
        entity: &impl Fn(u16) -> Option<Entity>,
        read: &impl Fn(u32, Entity) -> Option<Box<[u8]>>,
    ) {
        if self.pending.is_empty() {
            return;
        }
        let mut pending = std::mem::take(&mut self.pending);
        pending.sort_unstable();
        pending.dedup();
        for &edict in &pending {
            let entity = entity(edict);
            for (&field, index) in &mut self.fields {
                match entity {
                    Some(entity) => index.set(edict, read(field, entity)),
                    None => index.remove(edict),
                }
            }
        }
        pending.clear();
        self.pending = pending;
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn finds_in_edict_order_and_follows_changes() {
        let mut world = World::new();
        let entities: Vec<Entity> = (0..6).map(|_| world.spawn_empty().id()).collect();
        let values = std::cell::RefCell::new(vec![
            None,
            Some("door"),
            Some("light"),
            Some("door"),
            None,
            Some("door"),
        ]);
        let live = std::cell::RefCell::new(vec![true; 6]);

        let edicts = || {
            (0..6u16)
                .filter(|&e| live.borrow()[e as usize])
                .map(|e| (e, entities[e as usize]))
                .collect()
        };
        let entity = |e: u16| live.borrow()[e as usize].then(|| entities[e as usize]);
        let read = |_field: u32, entity: Entity| {
            let edict = entities.iter().position(|&e| e == entity)?;
            values.borrow()[edict].map(|v| Box::from(v.as_bytes()))
        };

        let mut index = StringFieldIndex::default();
        let find = |index: &mut StringFieldIndex, after| {
            index.find(7, after, b"door", edicts, entity, read).map(|(edict, _)| edict)
        };
        assert_eq!(find(&mut index, 0), Some(1));
        assert_eq!(find(&mut index, 1), Some(3));
        assert_eq!(find(&mut index, 3), Some(5));
        assert_eq!(find(&mut index, 5), None);

        // A store marks the edict.
        values.borrow_mut()[2] = Some("door");
        index.mark(2);
        assert_eq!(find(&mut index, 1), Some(2));

        // Freeing removes it.
        live.borrow_mut()[2] = false;
        index.remove(2);
        assert_eq!(find(&mut index, 1), Some(3));

        // An unmarked change is caught by the check and the index is rebuilt.
        values.borrow_mut()[3] = Some("light");
        assert_eq!(find(&mut index, 1), Some(5));
    }
}
