//! Typed indices and the vectors they index (CODING_GUIDELINES §3, rule 3).
//!
//! An IR stores each kind of node in an `IndexVec<Id, Node>` and refers to nodes by `Id`, a
//! `Copy` newtype over `u32` declared with `define_index!`. Indices of different kinds cannot be
//! mixed up, and side tables keyed by them are plain vectors.

use std::fmt;
use std::marker::PhantomData;
use std::ops::{Index, IndexMut};

/// An index into an `IndexVec`.
pub trait Idx: Copy + Eq + std::hash::Hash + fmt::Debug {
    fn from_usize(index: usize) -> Self;
    fn index(self) -> usize;
}

/// Declares a newtype over `u32` that implements `Idx`.
#[macro_export]
macro_rules! define_index {
    ($(#[$meta:meta])* $visibility:vis struct $name:ident;) => {
        $(#[$meta])*
        #[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, Debug)]
        $visibility struct $name(u32);

        impl $crate::base::index::Idx for $name {
            fn from_usize(index: usize) -> Self {
                Self(u32::try_from(index).expect("an IndexVec never holds more than u32::MAX items"))
            }

            fn index(self) -> usize {
                self.0 as usize
            }
        }
    };
}

/// A vector indexed by `I` instead of `usize`.
#[derive(Clone, PartialEq, Eq)]
pub struct IndexVec<I: Idx, T> {
    items: Vec<T>,
    marker: PhantomData<fn(&I)>,
}

impl<I: Idx, T> IndexVec<I, T> {
    pub fn new() -> Self {
        Self {
            items: Vec::new(),
            marker: PhantomData,
        }
    }

    /// Appends `item` and returns its index.
    pub fn push(&mut self, item: T) -> I {
        let index = self.next_index();
        self.items.push(item);
        index
    }

    /// The index the next `push` will return.
    pub fn next_index(&self) -> I {
        I::from_usize(self.items.len())
    }

    pub fn len(&self) -> usize {
        self.items.len()
    }

    pub fn is_empty(&self) -> bool {
        self.items.is_empty()
    }

    pub fn get(&self, index: I) -> Option<&T> {
        self.items.get(index.index())
    }

    /// Removes every item from `len` on. The parser uses it to discard the nodes built while
    /// speculating.
    pub fn truncate(&mut self, len: usize) {
        self.items.truncate(len);
    }

    pub fn iter(&self) -> std::slice::Iter<'_, T> {
        self.items.iter()
    }

    pub fn iter_enumerated(&self) -> impl Iterator<Item = (I, &T)> {
        self.items
            .iter()
            .enumerate()
            .map(|(index, item)| (I::from_usize(index), item))
    }
}

impl<I: Idx, T> Default for IndexVec<I, T> {
    fn default() -> Self {
        Self::new()
    }
}

impl<I: Idx, T> FromIterator<T> for IndexVec<I, T> {
    fn from_iter<Items: IntoIterator<Item = T>>(items: Items) -> Self {
        Self {
            items: items.into_iter().collect(),
            marker: PhantomData,
        }
    }
}

impl<I: Idx, T> Index<I> for IndexVec<I, T> {
    type Output = T;

    fn index(&self, index: I) -> &T {
        &self.items[index.index()]
    }
}

impl<I: Idx, T> IndexMut<I> for IndexVec<I, T> {
    fn index_mut(&mut self, index: I) -> &mut T {
        &mut self.items[index.index()]
    }
}

impl<I: Idx, T: fmt::Debug> fmt::Debug for IndexVec<I, T> {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        formatter
            .debug_map()
            .entries(self.iter_enumerated())
            .finish()
    }
}

#[cfg(test)]
mod tests {
    use super::{Idx, IndexVec};

    crate::define_index!(
        struct TestId;
    );

    #[test]
    fn push_returns_consecutive_indices() {
        let mut items: IndexVec<TestId, &str> = IndexVec::new();
        let first = items.push("a");
        let second = items.push("b");
        assert_eq!(first.index(), 0);
        assert_eq!(second.index(), 1);
        assert_eq!(items[second], "b");
        assert_eq!(items.next_index().index(), 2);
    }

    #[test]
    fn truncate_discards_the_tail() {
        let mut items: IndexVec<TestId, u8> = IndexVec::new();
        items.push(1);
        let mark = items.len();
        items.push(2);
        items.push(3);
        items.truncate(mark);
        assert_eq!(items.len(), 1);
        assert_eq!(items.next_index().index(), 1);
    }
}
