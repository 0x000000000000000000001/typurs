use std::collections::HashMap;
use std::hash::{BuildHasherDefault, Hash, Hasher};
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{Arc, Condvar, Mutex, RwLock};

#[derive(Default)]
struct FastHasher(u64);

impl Hasher for FastHasher {
    #[inline]
    fn finish(&self) -> u64 {
        self.0
    }

    #[inline]
    fn write(&mut self, mut bytes: &[u8]) {
        const K: u64 = 0x517cc1b727220a95;
        let mut h = self.0;
        while bytes.len() >= 8 {
            let chunk = u64::from_ne_bytes([
                bytes[0], bytes[1], bytes[2], bytes[3], bytes[4], bytes[5], bytes[6], bytes[7],
            ]);
            h = (h.rotate_left(5) ^ chunk).wrapping_mul(K);
            bytes = &bytes[8..];
        }
        if bytes.len() >= 4 {
            let chunk = u32::from_ne_bytes([bytes[0], bytes[1], bytes[2], bytes[3]]) as u64;
            h = (h.rotate_left(5) ^ chunk).wrapping_mul(K);
            bytes = &bytes[4..];
        }
        for &b in bytes {
            h = (h.rotate_left(5) ^ b as u64).wrapping_mul(K);
        }
        self.0 = h;
    }
}

type FastMap<V> = HashMap<String, V, BuildHasherDefault<FastHasher>>;

struct InFlightSlot<V> {
    val: Mutex<Option<V>>,
    cond: Condvar,
}

type InFlightMap<V> = HashMap<String, Option<Arc<InFlightSlot<V>>>, BuildHasherDefault<FastHasher>>;

struct LiveShard<V> {
    map: RwLock<FastMap<V>>,
    in_flight: Mutex<InFlightMap<V>>,
}

const SHARDS: usize = 64;

#[inline]
fn shard_index(key: &str) -> usize {
    let mut h = FastHasher::default();
    key.hash(&mut h);
    (h.finish() as usize) & (SHARDS - 1)
}

enum SharedMapInner<V> {
    Live(Box<[LiveShard<V>; SHARDS]>),
    Frozen {
        shards: Box<[FastMap<V>; SHARDS]>,
        has_overflow: AtomicBool,
        overflow: RwLock<FastMap<V>>,
    },
}

impl<V: Clone> SharedMapInner<V> {
    fn new() -> Self {
        Self::Live(Box::new(std::array::from_fn(|_| LiveShard {
            map: RwLock::new(FastMap::default()),
            in_flight: Mutex::new(InFlightMap::default()),
        })))
    }

    #[inline]
    fn get(&self, key: &str) -> Option<V> {
        match self {
            Self::Frozen { shards, has_overflow, overflow } => {
                if let Some(v) = shards[shard_index(key)].get(key) {
                    return Some(v.clone());
                }
                if !has_overflow.load(Ordering::Acquire) {
                    return None;
                }
                overflow.read().unwrap().get(key).cloned()
            }
            Self::Live(shards) => {
                let s = &shards[shard_index(key)];
                s.map.read().unwrap().get(key).cloned()
            }
        }
    }

    fn begin_or_wait(&self, key: &str) -> Option<V> {
        if let Some(v) = self.get(key) {
            return Some(v);
        }
        match self {
            Self::Frozen { .. } => None,
            Self::Live(shards) => {
                let s = &shards[shard_index(key)];
                let wait_slot = {
                    let mut fl = s.in_flight.lock().unwrap();
                    if let Some(v) = s.map.read().unwrap().get(key).cloned() {
                        return Some(v);
                    }
                    if let Some(existing) = fl.get_mut(key) {
                        let slot = existing
                            .get_or_insert_with(|| {
                                Arc::new(InFlightSlot {
                                    val: Mutex::new(None),
                                    cond: Condvar::new(),
                                })
                            })
                            .clone();
                        Some(slot)
                    } else {
                        fl.insert(key.to_owned(), None);
                        None
                    }
                };
                if let Some(slot) = wait_slot {
                    let mut g = slot.val.lock().unwrap();
                    while g.is_none() {
                        g = slot.cond.wait(g).unwrap();
                    }
                    g.clone()
                } else {
                    None
                }
            }
        }
    }

    fn insert_if_absent(&self, key: String, val: V) -> V {
        match self {
            Self::Frozen { has_overflow, overflow, .. } => {
                let mut g = overflow.write().unwrap();
                let res = g.entry(key).or_insert(val).clone();
                has_overflow.store(true, Ordering::Release);
                res
            }
            Self::Live(shards) => {
                let s = &shards[shard_index(&key)];
                let mut g = s.map.write().unwrap();
                g.entry(key).or_insert(val).clone()
            }
        }
    }

    fn finish(&self, key: String, val: V) -> V {
        match self {
            Self::Frozen { has_overflow, overflow, .. } => {
                let mut g = overflow.write().unwrap();
                let res = g.entry(key).or_insert(val).clone();
                has_overflow.store(true, Ordering::Release);
                res
            }
            Self::Live(shards) => {
                let s = &shards[shard_index(&key)];
                let stored = {
                    let mut g = s.map.write().unwrap();
                    g.entry(key.clone()).or_insert(val).clone()
                };
                let slot = s.in_flight.lock().unwrap().remove(&key).flatten();
                if let Some(slot) = slot {
                    let mut sg = slot.val.lock().unwrap();
                    *sg = Some(stored.clone());
                    slot.cond.notify_all();
                }
                stored
            }
        }
    }

    fn snapshot(&self) -> Self {
        match self {
            Self::Live(shards) => {
                let frozen_shards: Box<[FastMap<V>; SHARDS]> = Box::new(std::array::from_fn(|i| {
                    std::mem::take(&mut *shards[i].map.write().unwrap())
                }));
                Self::Frozen {
                    shards: frozen_shards,
                    has_overflow: AtomicBool::new(false),
                    overflow: RwLock::new(FastMap::default()),
                }
            }
            Self::Frozen { shards, has_overflow, overflow } => {
                let mut merged = shards.clone();
                if has_overflow.load(Ordering::Acquire) {
                    let ov = overflow.read().unwrap();
                    for (k, v) in ov.iter() {
                        merged[shard_index(k)].insert(k.clone(), v.clone());
                    }
                }
                Self::Frozen {
                    shards: merged,
                    has_overflow: AtomicBool::new(false),
                    overflow: RwLock::new(FastMap::default()),
                }
            }
        }
    }
}

pub struct SharedMap<V>(SharedMapInner<V>);

pub fn newSharedMap<V: Clone>() -> SharedMap<V> {
    SharedMap(SharedMapInner::new())
}

#[inline]
pub fn lookupSharedImpl<V: Clone, R>(
    nothing: R,
    just: impl Fn(V) -> R,
    map: &SharedMap<V>,
    key: &str,
) -> R {
    match map.0.get(key) {
        Some(value) => just(value),
        None => nothing,
    }
}

#[inline]
pub fn beginSharedImpl<V: Clone, R>(
    nothing: R,
    just: impl Fn(V) -> R,
    map: &SharedMap<V>,
    key: &str,
) -> R {
    match map.0.begin_or_wait(key) {
        Some(value) => just(value),
        None => nothing,
    }
}

#[inline]
pub fn insertShared<V: Clone>(map: &SharedMap<V>, key: String, val: V) -> V {
    map.0.insert_if_absent(key, val)
}

#[inline]
pub fn finishShared<V: Clone>(map: &SharedMap<V>, key: String, val: V) -> V {
    map.0.finish(key, val)
}

pub fn freezeShared<V: Clone>(map: &SharedMap<V>) -> SharedMap<V> {
    SharedMap(map.0.snapshot())
}
