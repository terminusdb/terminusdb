//! The way back from a cell of a list to the links that hold the list.
//!
//! The way is as long as the list before the cell. The check of a commit goes it
//! to know the property of a changed cell, and the event of the same commit goes
//! it to name the changed document, so the last answers are kept for the layer
//! they were read from. A layer never changes.

use std::{
    collections::{HashMap, HashSet},
    sync::{Mutex, PoisonError},
};

use swipl::{predicates, result::PrologError};
use terminusdb_store_prolog::layer::WrappedLayer;

use crate::{consts::RDF_REST, terminus_store::Layer};

/// A link from outside to the first cell of a list.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, PartialOrd, Ord)]
struct ListLink {
    subject: u64,
    predicate: u64,
    head: u64,
}

#[derive(Default)]
struct KnownHeads {
    layer: [u32; 5],
    heads: HashMap<u64, u64>,
}

static KNOWN_HEADS: Mutex<Option<KnownHeads>> = Mutex::new(None);

/// The first cells of the lists that `list_links` went back to in this layer, for
/// each cell that only one way leads to.
pub(crate) fn known_heads(layer: &impl Layer) -> HashMap<u64, u64> {
    match KNOWN_HEADS
        .lock()
        .unwrap_or_else(PoisonError::into_inner)
        .as_ref()
    {
        Some(known) if known.layer == layer.name() => known.heads.clone(),
        _ => HashMap::new(),
    }
}

/// Each cell is seen once, so many changes in one long list stay in proportion to
/// the list.
fn list_links(layer: &impl Layer, cells: &[u64]) -> (Vec<ListLink>, HashMap<u64, u64>) {
    let rest = layer.predicate_id(RDF_REST);
    let mut seen_from: HashMap<u64, u64> = HashMap::new();
    let mut links: HashSet<ListLink> = HashSet::new();
    let mut heads: HashMap<u64, u64> = HashMap::new();
    for &start in cells {
        let mut waiting = vec![start];
        let mut one_way = true;
        let mut head = None;
        while let Some(cell) = waiting.pop() {
            if let Some(other_start) = seen_from.get(&cell) {
                head = heads.get(other_start).copied();
                continue;
            }
            seen_from.insert(cell, start);
            let mut ways = 0;
            for link in layer.triples_o(cell) {
                ways += 1;
                if Some(link.predicate) == rest {
                    waiting.push(link.subject);
                } else {
                    head = Some(cell);
                    links.insert(ListLink {
                        subject: link.subject,
                        predicate: link.predicate,
                        head: cell,
                    });
                }
            }
            one_way &= ways == 1;
        }
        if let (true, Some(head)) = (one_way, head) {
            heads.insert(start, head);
        }
    }
    let mut links: Vec<ListLink> = links.into_iter().collect();
    links.sort_unstable();
    (links, heads)
}

predicates! {
    /// Signature: list_link(+Layer, +Cells, -Subject, -Predicate, -Head)
    ///
    /// Enumerates the links from outside to the lists that hold Cells. Every
    /// argument but Layer is a number in the layer.
    #[module("$changes")]
    nondet fn list_link<Vec<ListLink>>(_context, layer_term, cells_term, subject_term, predicate_term, head_term) {
        setup => {
            let layer: WrappedLayer = layer_term.get_ex()?;
            let cells: Vec<u64> = cells_term.get_ex()?;
            let (mut links, heads) = list_links(&*layer, &cells);
            *KNOWN_HEADS.lock().unwrap_or_else(PoisonError::into_inner) = Some(KnownHeads {
                layer: layer.name(),
                heads,
            });
            links.reverse();
            Ok(Some(links))
        },
        call(links) => {
            match links.pop() {
                Some(link) => {
                    subject_term.unify(link.subject)?;
                    predicate_term.unify(link.predicate)?;
                    head_term.unify(link.head)?;
                    Ok(!links.is_empty())
                }
                None => Err(PrologError::Failure),
            }
        }
    }
}

pub fn register() {
    register_list_link();
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::consts::RDF_FIRST;
    use terminusdb_store_prolog::terminus_store::{
        layer::ValueTriple,
        open_sync_memory_store,
        store::sync::{SyncStoreLayer, SyncStoreLayerBuilder},
    };

    fn link(builder: &SyncStoreLayerBuilder, subject: &str, predicate: &str, object: &str) {
        builder
            .add_value_triple(ValueTriple::new_node(subject, predicate, object))
            .unwrap();
    }

    fn layer(links: &[(&str, &str, &str)]) -> SyncStoreLayer {
        let builder = open_sync_memory_store().create_base_layer().unwrap();
        for (subject, predicate, object) in links {
            link(&builder, subject, predicate, object);
        }
        builder.commit().unwrap()
    }

    fn held(layer: &SyncStoreLayer, cells: &[&str]) -> Vec<(String, String)> {
        let ids: Vec<u64> = cells
            .iter()
            .map(|cell| layer.subject_id(cell).unwrap())
            .collect();
        list_links(layer, &ids)
            .0
            .iter()
            .map(|link| {
                (
                    layer.id_subject(link.subject).unwrap(),
                    layer.id_predicate(link.predicate).unwrap(),
                )
            })
            .collect()
    }

    #[test]
    fn cells_lead_to_the_link_that_holds_their_list() {
        let layer = layer(&[
            ("doc", "list", "a"),
            ("a", RDF_FIRST, "x"),
            ("a", RDF_REST, "b"),
            ("b", RDF_FIRST, "x"),
            ("b", RDF_REST, "c"),
            ("c", RDF_FIRST, "x"),
        ]);
        let expected = vec![("doc".to_string(), "list".to_string())];
        assert_eq!(held(&layer, &["c"]), expected);
        assert_eq!(held(&layer, &["b", "a", "c"]), expected);

        let c = layer.subject_id("c").unwrap();
        let a = layer.subject_id("a").unwrap();
        let b = layer.subject_id("b").unwrap();
        assert_eq!(
            list_links(&layer, &[c, b, a]).1,
            HashMap::from([(c, a), (b, a), (a, a)])
        );
    }

    #[test]
    fn a_shared_tail_leads_to_every_list_and_has_no_one_head() {
        let layer = layer(&[
            ("doc1", "list", "a"),
            ("doc2", "other", "b"),
            ("a", RDF_REST, "tail"),
            ("b", RDF_REST, "tail"),
            ("tail", RDF_FIRST, "x"),
        ]);
        let mut both = held(&layer, &["tail"]);
        both.sort();
        assert_eq!(
            both,
            vec![
                ("doc1".to_string(), "list".to_string()),
                ("doc2".to_string(), "other".to_string())
            ]
        );
        let tail = layer.subject_id("tail").unwrap();
        assert!(list_links(&layer, &[tail]).1.is_empty());
    }

    #[test]
    fn a_list_that_comes_back_to_itself_ends() {
        let layer = layer(&[("a", RDF_REST, "b"), ("b", RDF_REST, "a")]);
        assert!(held(&layer, &["a"]).is_empty());
    }
}
