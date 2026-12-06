//! What is on each BEL, by (tile x, tile y, BEL index), as a flat array.
//!
//! The annealer asks who holds a BEL several times for every BEL of every
//! tile it considers moving a cell to; hashing the three numbers for each
//! question was a fifth of its time on large designs. The array grows to
//! hold whatever is put in it, so it needs no device to size it.

/// A map from (tile x, tile y, BEL index) to `T`
#[derive(Debug, Clone, Default)]
pub(crate) struct SiteMap<T> {
    /// Tiles per row
    width: usize,
    /// BELs per tile
    bels: usize,
    /// By `(y * width + x) * bels + bel`
    slots: Vec<Option<T>>,
}

impl<T: Copy> SiteMap<T> {
    pub fn new() -> Self {
        Self {
            width: 0,
            bels: 0,
            slots: Vec::new(),
        }
    }

    fn index(&self, &(x, y, bel): &(u32, u32, usize)) -> Option<usize> {
        ((x as usize) < self.width && bel < self.bels)
            .then(|| (y as usize * self.width + x as usize) * self.bels + bel)
            .filter(|&i| i < self.slots.len())
    }

    /// Make room for `(x, y, bel)`, and some beyond it so that a run of
    /// insertions further and further out lays the array out again only a
    /// few times
    fn grow(&mut self, (x, y, bel): (u32, u32, usize)) {
        let height = self.slots.len().checked_div(self.width * self.bels);
        let height = height.unwrap_or(0);
        let room = |have: usize, need: usize| {
            if need < have {
                have
            } else {
                (need + 1).max(have + have / 2)
            }
        };
        let (width, bels) = (room(self.width, x as usize), room(self.bels, bel));
        let rows = room(height, y as usize);
        let mut slots = vec![None; width * rows * bels];
        for (i, value) in self.slots.iter().enumerate() {
            if value.is_some() {
                let (tile, b) = (i / self.bels, i % self.bels);
                let (ty, tx) = (tile / self.width, tile % self.width);
                slots[(ty * width + tx) * bels + b] = *value;
            }
        }
        (self.width, self.bels, self.slots) = (width, bels, slots);
    }

    pub fn get(&self, key: &(u32, u32, usize)) -> Option<&T> {
        self.index(key).and_then(|i| self.slots[i].as_ref())
    }

    pub fn contains_key(&self, key: &(u32, u32, usize)) -> bool {
        self.get(key).is_some()
    }

    /// Put `value` at `key`; returns what was there
    pub fn insert(&mut self, key: (u32, u32, usize), value: T) -> Option<T> {
        let i = match self.index(&key) {
            Some(i) => i,
            None => {
                self.grow(key);
                self.index(&key).expect("the map grew to hold the key")
            }
        };
        self.slots[i].replace(value)
    }

    /// Clear `key`; returns what was there
    pub fn remove(&mut self, key: &(u32, u32, usize)) -> Option<T> {
        self.index(key).and_then(|i| self.slots[i].take())
    }
}

impl<T: Copy> FromIterator<((u32, u32, usize), T)> for SiteMap<T> {
    fn from_iter<I: IntoIterator<Item = ((u32, u32, usize), T)>>(iter: I) -> Self {
        let entries: Vec<_> = iter.into_iter().collect();
        let mut map = Self::new();
        // Size it once, for the furthest entry on each axis
        let far = entries.iter().fold((0, 0, 0), |far, &((x, y, bel), _)| {
            (far.0.max(x), far.1.max(y), far.2.max(bel))
        });
        if !entries.is_empty() {
            map.grow(far);
        }
        for (key, value) in entries {
            map.insert(key, value);
        }
        map
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// The map answers as a hash map of the same insertions and removals
    /// does, wherever the keys fall and in whatever order it has to grow
    #[test]
    fn a_site_map_answers_as_a_hash_map_does() {
        use rand::{Rng, SeedableRng};
        let mut rng = rand::rngs::StdRng::seed_from_u64(3);
        let mut map = SiteMap::new();
        let mut reference = std::collections::HashMap::new();
        for step in 0..20_000u32 {
            // Keys reach further out as the run goes on
            let reach = 2 + step / 400;
            let key = (
                rng.gen_range(0..reach),
                rng.gen_range(0..reach * 2),
                rng.gen_range(0..(reach as usize).min(40)),
            );
            match rng.gen_range(0..3) {
                0 => assert_eq!(map.insert(key, step), reference.insert(key, step)),
                1 => assert_eq!(map.remove(&key), reference.remove(&key)),
                _ => {
                    assert_eq!(map.get(&key), reference.get(&key));
                    assert_eq!(map.contains_key(&key), reference.contains_key(&key));
                }
            }
        }
        let collected: SiteMap<u32> = reference.iter().map(|(&k, &v)| (k, v)).collect();
        for x in 0..60 {
            for y in 0..120 {
                for bel in 0..45 {
                    let key = (x, y, bel);
                    assert_eq!(map.get(&key), reference.get(&key));
                    assert_eq!(collected.get(&key), reference.get(&key));
                }
            }
        }
    }
}
