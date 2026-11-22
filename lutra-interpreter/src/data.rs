use std::rc;
use std::vec;

use lutra_bin::bytes;

/// A buffer of data, stored in not contingent chunks.
///
/// Allows O(1) shallow copy and O(log n) advance, but does not support modifying
/// underlying buffers.
#[derive(Debug, Clone)]
#[allow(private_interfaces)]
pub enum Data {
    Single(Slice),
    Combined(CombinedSlices),
}

impl Data {
    pub fn new(bytes: vec::Vec<u8>) -> Self {
        Data::Single(Slice::new(bytes))
    }

    /// Concatenates two buffers.
    pub fn combine(self, other: Data) -> Self {
        Data::concat([self, other])
    }

    /// Concatenates many buffers at once.
    ///
    /// Prefer this over repeated [Data::combine], which would nest buffers.
    pub fn concat(parts: impl IntoIterator<Item = Data>) -> Self {
        let mut parts: vec::Vec<Data> = parts.into_iter().filter(|p| p.has_remaining()).collect();

        match parts.len() {
            0 => Data::new(vec![]),
            1 => parts.pop().unwrap(),
            _ => Data::Combined(CombinedSlices::new(parts)),
        }
    }

    pub fn get(&self, index: usize) -> Option<u8> {
        self.chunk_at(index).first().copied()
    }

    pub fn chunk(&self) -> &[u8] {
        self.chunk_at(0)
    }

    /// Returns the contiguous chunk starting `offset` bytes after the current position.
    fn chunk_at(&self, offset: usize) -> &[u8] {
        match self {
            Data::Single(slice) => slice.chunk_at(offset),
            Data::Combined(combined) => combined.chunk_at(offset),
        }
    }

    pub fn advance(&mut self, bytes: usize) {
        match self {
            Data::Single(slice) => slice.advance(bytes),
            Data::Combined(combined) => combined.advance(bytes),
        }
    }

    pub fn remaining(&self) -> usize {
        match self {
            Data::Single(s) => s.remaining(),
            Data::Combined(c) => c.remaining(),
        }
    }

    pub fn has_remaining(&self) -> bool {
        self.remaining() > 0
    }

    pub fn flatten(&self) -> vec::Vec<u8> {
        let mut out = vec::Vec::with_capacity(self.remaining());
        self.write_all(&mut out);
        out
    }

    pub fn write_all(&self, w: &mut vec::Vec<u8>) {
        self.write_n(w, self.remaining());
    }

    pub fn flatten_n(&self, n: usize) -> Vec<u8> {
        let mut out = Vec::with_capacity(n);
        let m = self.write_n(&mut out, n);
        assert_eq!(m, 0);
        out
    }

    /// Writes up to `n` bytes into `w`. Returns the number of bytes that could
    /// not be written because this buffer ran out.
    pub fn write_n(&self, w: &mut vec::Vec<u8>, n: usize) -> usize {
        self.write_from(0, w, n)
    }

    /// Writes up to `n` bytes, starting `offset` bytes after the current position.
    fn write_from(&self, offset: usize, w: &mut vec::Vec<u8>, n: usize) -> usize {
        match self {
            Data::Single(s) => s.write_from(offset, w, n),
            Data::Combined(c) => c.write_from(offset, w, n),
        }
    }
}

#[derive(Debug, Clone)]
struct Slice {
    buf: rc::Rc<[u8]>,
    offset: usize,
}

impl Slice {
    fn new(bytes: vec::Vec<u8>) -> Self {
        let buf: rc::Rc<[u8]> = rc::Rc::from(bytes);
        Slice { buf, offset: 0 }
    }

    fn chunk_at(&self, offset: usize) -> &[u8] {
        self.buf.get(self.offset + offset..).unwrap_or(&[])
    }

    fn advance(&mut self, bytes: usize) {
        self.offset += bytes;
        if self.offset > self.buf.len() {
            panic!()
        }
    }

    fn remaining(&self) -> usize {
        self.buf.len() - self.offset
    }

    fn write_from(&self, offset: usize, w: &mut vec::Vec<u8>, n: usize) -> usize {
        let chunk = self.chunk_at(offset);
        let written = usize::min(n, chunk.len());
        w.extend_from_slice(&chunk[..written]);
        n - written
    }
}

/// Concatenation of multiple [Data] parts.
///
/// Parts are shared and immutable, so cloning is O(1).
/// Position is tracked with a cursor, so advancing is O(log parts).
#[derive(Debug, Clone)]
struct CombinedSlices {
    /// Shared, immutable list of parts.
    /// (single thin pointer, to keep [Data] small)
    parts: rc::Rc<Parts>,

    /// Current position, measured from the start of `parts[0]`.
    pos: usize,

    /// Index of the part that contains `pos` (or `parts.len()` when exhausted).
    part: usize,
}

#[derive(Debug)]
struct Parts {
    /// Concatenated parts. Each part is non-empty.
    data: Box<[Data]>,

    /// Cumulative end positions of parts: `ends[i] = sum(data[..=i].remaining())`.
    ends: Box<[usize]>,
}

impl CombinedSlices {
    fn new(parts: vec::Vec<Data>) -> Self {
        let mut ends = Vec::with_capacity(parts.len());
        let mut end = 0;
        for p in &parts {
            debug_assert!(p.has_remaining());
            end += p.remaining();
            ends.push(end);
        }
        CombinedSlices {
            parts: rc::Rc::new(Parts {
                data: parts.into(),
                ends: ends.into(),
            }),
            pos: 0,
            part: 0,
        }
    }

    fn total(&self) -> usize {
        self.parts.ends.last().copied().unwrap_or(0)
    }

    fn part_start(&self, part: usize) -> usize {
        if part == 0 {
            0
        } else {
            self.parts.ends[part - 1]
        }
    }

    /// Finds the part that contains absolute position `abs`.
    fn locate(&self, abs: usize) -> usize {
        // fast path: current part
        if self.part < self.parts.data.len()
            && self.part_start(self.part) <= abs
            && abs < self.parts.ends[self.part]
        {
            return self.part;
        }
        self.parts.ends.partition_point(|e| *e <= abs)
    }

    fn chunk_at(&self, offset: usize) -> &[u8] {
        let abs = self.pos + offset;
        let part = self.locate(abs);
        match self.parts.data.get(part) {
            Some(p) => p.chunk_at(abs - self.part_start(part)),
            None => &[],
        }
    }

    fn advance(&mut self, bytes: usize) {
        self.pos += bytes;
        if self.pos > self.total() {
            panic!()
        }
        self.part = self.locate(self.pos);
    }

    fn remaining(&self) -> usize {
        self.total() - self.pos
    }

    fn write_from(&self, offset: usize, w: &mut vec::Vec<u8>, mut n: usize) -> usize {
        let abs = self.pos + offset;
        let first = self.locate(abs);
        for (i, part) in self.parts.data.iter().enumerate().skip(first) {
            if n == 0 {
                break;
            }
            let part_offset = if i == first {
                abs - self.part_start(i)
            } else {
                0
            };
            n = part.write_from(part_offset, w, n);
        }
        n
    }
}

impl bytes::Buf for Data {
    fn remaining(&self) -> usize {
        self.remaining()
    }

    fn chunk(&self) -> &[u8] {
        self.chunk()
    }

    fn advance(&mut self, cnt: usize) {
        self.advance(cnt);
    }

    fn has_remaining(&self) -> bool {
        self.has_remaining()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn slice_clone_is_independent() {
        let my_buf = Data::new(vec![0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10]);

        let mut skipped = my_buf.clone(); // this is cheap
        skipped.advance(3);

        assert_eq!(my_buf.get(0), Some(0)); // the original buffer has not moved
        assert_eq!(skipped.get(0), Some(3)); // but the cloned one has
    }

    fn sample() -> Data {
        // nested: [0, 1] ++ ([2] ++ [3, 4]) ++ [5, 6, 7]
        let mut tail = Data::new(vec![9, 9, 5, 6, 7]);
        tail.advance(2);
        Data::concat([
            Data::new(vec![0, 1]),
            Data::new(vec![]),
            Data::concat([Data::new(vec![2]), Data::new(vec![3, 4])]),
            tail,
        ])
    }

    #[test]
    fn combined_get_and_flatten() {
        let data = sample();
        assert_eq!(data.remaining(), 8);
        assert_eq!(data.flatten(), vec![0, 1, 2, 3, 4, 5, 6, 7]);
        for i in 0..8 {
            assert_eq!(data.get(i), Some(i as u8));
        }
        assert_eq!(data.get(8), None);
    }

    #[test]
    fn combined_advance() {
        for skip in 0..=8 {
            let mut data = sample();
            data.advance(skip);
            let expected: Vec<u8> = (skip as u8..8).collect();
            assert_eq!(data.remaining(), 8 - skip);
            assert_eq!(data.flatten(), expected);
            assert_eq!(data.has_remaining(), skip < 8);
            assert_eq!(data.chunk().first().copied(), expected.first().copied());
        }
    }

    #[test]
    fn combined_advance_in_steps() {
        let mut data = sample();
        let mut seen = vec![];
        while data.has_remaining() {
            seen.extend_from_slice(&data.chunk()[..1]);
            data.advance(1);
        }
        assert_eq!(seen, vec![0, 1, 2, 3, 4, 5, 6, 7]);
    }

    #[test]
    fn combined_write_n() {
        let mut data = sample();
        data.advance(1);
        let mut out = vec![];
        assert_eq!(data.write_n(&mut out, 4), 0);
        assert_eq!(out, vec![1, 2, 3, 4]);

        let mut out = vec![];
        assert_eq!(data.write_n(&mut out, 10), 3);
        assert_eq!(out, vec![1, 2, 3, 4, 5, 6, 7]);
    }
}
