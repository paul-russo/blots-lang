//! The allocator of the `blots` binary: pools for small blocks, the system allocator for the
//! rest, plus a hint for large blocks.
//!
//! An interpreter allocates small blocks at a furious rate (the nodes of a syntax tree, the
//! code of a statement, every list, string and closure a program creates) and gives most of
//! them back almost at once. A general-purpose allocator spends a few hundred instructions on
//! each round trip once its shortcuts overflow, which is more than the interpreter spends on
//! whatever it wanted the block for. So blocks of up to [`pool::MAX_SIZE`] bytes are served
//! from per-thread free lists, one for each size, where taking or returning a block is a
//! handful of instructions. See [`pool`] for what that costs.
//!
//! A program that builds a list of a few million elements writes to tens of megabytes of
//! memory the process has never touched, and with 4 KiB pages the kernel is asked for every
//! one of them separately; those page faults can take longer than computing the elements. On
//! Linux, blocks that are large enough are therefore marked as candidates for transparent
//! huge pages, which are faulted in 2 MiB at a time. (Where the system's huge page policy is
//! "always" that happens anyway; the more common "madvise" policy leaves it to programs to
//! ask.)

use std::alloc::{GlobalAlloc, Layout, System};
use std::ptr;

pub struct Allocator;

// SAFETY: a block comes either from a pool or from the system allocator, and which of the two
// is a function of its layout alone, so every block goes back to where it came from. Pooled
// blocks are aligned to `pool::GRANULE`, which is all a pooled layout may ask for. The hint
// does not alter the content or the validity of a block.
unsafe impl GlobalAlloc for Allocator {
    #[inline]
    unsafe fn alloc(&self, layout: Layout) -> *mut u8 {
        if pool::takes(layout.size(), layout.align()) {
            return pool::alloc(layout.size());
        }

        // SAFETY: the caller upholds the contract of `GlobalAlloc::alloc`.
        let block = unsafe { System.alloc(layout) };
        huge_pages::suggest(block, layout.size());

        block
    }

    #[inline]
    unsafe fn alloc_zeroed(&self, layout: Layout) -> *mut u8 {
        if pool::takes(layout.size(), layout.align()) {
            let block = pool::alloc(layout.size());
            if !block.is_null() {
                // SAFETY: the block is at least as long as the layout.
                unsafe { ptr::write_bytes(block, 0, layout.size()) };
            }

            return block;
        }

        // SAFETY: the caller upholds the contract of `GlobalAlloc::alloc_zeroed`.
        let block = unsafe { System.alloc_zeroed(layout) };
        huge_pages::suggest(block, layout.size());

        block
    }

    #[inline]
    unsafe fn dealloc(&self, block: *mut u8, layout: Layout) {
        if pool::takes(layout.size(), layout.align()) {
            // SAFETY: a block of a layout the pools take came from them.
            return unsafe { pool::dealloc(block, layout.size()) };
        }

        // SAFETY: the caller upholds the contract of `GlobalAlloc::dealloc`.
        unsafe { System.dealloc(block, layout) }
    }

    #[inline]
    unsafe fn realloc(&self, block: *mut u8, layout: Layout, new_size: usize) -> *mut u8 {
        let was_pooled = pool::takes(layout.size(), layout.align());
        let is_pooled = pool::takes(new_size, layout.align());

        if !was_pooled && !is_pooled {
            // SAFETY: the caller upholds the contract of `GlobalAlloc::realloc`.
            let block = unsafe { System.realloc(block, layout, new_size) };
            huge_pages::suggest(block, new_size);

            return block;
        }

        if was_pooled && is_pooled && pool::same_block(layout.size(), new_size) {
            return pool::restore(block);
        }

        let Ok(new_layout) = Layout::from_size_align(new_size, layout.align()) else {
            return ptr::null_mut();
        };

        // SAFETY: the new layout has a non-zero size, since the caller passes one; the two
        // blocks are distinct, and each is at least as long as the smaller of the two sizes.
        unsafe {
            let new_block = self.alloc(new_layout);
            if !new_block.is_null() {
                ptr::copy_nonoverlapping(block, new_block, layout.size().min(new_size));
                self.dealloc(block, layout);
            }

            new_block
        }
    }
}

/// Free lists of small blocks.
///
/// Every size that is a multiple of [`GRANULE`] up to [`MAX_SIZE`] has a list of its own. A
/// block that is given back goes to the front of the list of its size and is the first to be
/// handed out again; when a list is empty, a block is cut from a chunk obtained from the
/// system allocator. Blocks carry no header: Rust says how large a block is when it returns
/// it.
///
/// The simplicity has a price. A block never changes size, and chunks are never returned to
/// the system, so memory freed at one size cannot serve requests of another: a program that
/// frees a great many small blocks of one size and then allocates as many of a different size
/// uses the sum of the two. Blocks above [`MAX_SIZE`], which is where most of the memory of
/// such a program would be, are not affected.
///
/// Each thread has its own lists, which is what makes them cheap. A block may be returned on
/// another thread than the one it was allocated on; it then joins that thread's lists. The
/// lists of a thread that ends are not reclaimed.
mod pool {
    use super::huge_pages;
    use std::alloc::{GlobalAlloc, Layout, System};
    use std::cell::Cell;
    use std::ptr;
    use std::sync::atomic::{AtomicPtr, Ordering};

    /// Block sizes are multiples of this, and blocks are aligned to it.
    pub const GRANULE: usize = 16;

    /// The largest block that comes from the pools.
    pub const MAX_SIZE: usize = 512;

    const CLASSES: usize = MAX_SIZE / GRANULE;

    /// The size of the first chunk a thread gets from the system; each one after it is twice
    /// as large as the one before, up to [`MAX_CHUNK`]. Pages of a chunk that are never
    /// written to are never backed by memory.
    const FIRST_CHUNK: usize = 64 << 10;

    const MAX_CHUNK: usize = 4 << 20;

    /// Header placed at the front of each chunk so a pointer returned by a caller — whose
    /// provenance may have been narrowed to a smaller layout within its size class — can
    /// recover the chunk's full provenance on reuse or in-place growth. Chunks are never
    /// freed, so published headers stay valid and immutable forever.
    struct Chunk {
        base: *mut u8,
        len: usize,
        next: *mut Chunk,
    }

    const CHUNK_HEADER: usize = size_of::<Chunk>().next_multiple_of(GRANULE);

    const _: () = assert!(align_of::<Chunk>() <= GRANULE);

    static CHUNKS: AtomicPtr<Chunk> = AtomicPtr::new(ptr::null_mut());

    /// # Safety
    /// `chunk` must be the start of a newly allocated, unshared block of `len` bytes aligned
    /// to [`GRANULE`], with `len >= CHUNK_HEADER`, that is never returned to the system.
    unsafe fn register_chunk(chunk: *mut u8, len: usize) {
        let node = chunk.cast::<Chunk>();
        let mut head = CHUNKS.load(Ordering::Relaxed);

        loop {
            // SAFETY: `node` is aligned, valid for writes, and not yet published.
            unsafe {
                node.write(Chunk {
                    base: chunk,
                    len,
                    next: head,
                });
            }

            match CHUNKS.compare_exchange_weak(head, node, Ordering::Release, Ordering::Relaxed) {
                Ok(_) => return,
                Err(current) => head = current,
            }
        }
    }

    #[cold]
    #[inline(never)]
    fn restore_from_chunks(block: *mut u8) -> *mut u8 {
        let addr = block.addr();
        let mut node = CHUNKS.load(Ordering::Acquire);

        while !node.is_null() {
            // SAFETY: every published header is initialized, aligned, immutable, and live for
            // the remainder of the process.
            let chunk = unsafe { node.read() };
            if addr.wrapping_sub(chunk.base.addr()) < chunk.len {
                return chunk.base.with_addr(addr);
            }

            node = chunk.next;
        }

        debug_assert!(false, "pooled block does not belong to any allocated chunk");
        block
    }

    struct Pools {
        /// For each size class, the block that was freed last. The first word of a free block
        /// holds the address of the one freed before it.
        free: [Cell<*mut u8>; CLASSES],

        /// Base pointer of the current chunk with the full provenance returned by the system.
        chunk_base: Cell<*mut u8>,

        /// The part of the current chunk that has not been handed out.
        fresh: Cell<*mut u8>,
        fresh_end: Cell<*mut u8>,

        next_chunk: Cell<usize>,
    }

    thread_local! {
        // A constant initialiser and nothing to drop: reaching the pools takes no check and
        // never allocates, on the targets with native thread-locals that `build.rs` allows.
        static POOLS: Pools = const {
            Pools {
                free: [const { Cell::new(ptr::null_mut()) }; CLASSES],
                chunk_base: Cell::new(ptr::null_mut()),
                fresh: Cell::new(ptr::null_mut()),
                fresh_end: Cell::new(ptr::null_mut()),
                next_chunk: Cell::new(FIRST_CHUNK),
            }
        };
    }

    /// The size class of blocks that hold `size` bytes. A size of zero has none: its class is
    /// out of range.
    #[inline(always)]
    fn class(size: usize) -> usize {
        size.wrapping_sub(1) / GRANULE
    }

    /// Whether blocks of this layout come from the pools.
    #[inline(always)]
    pub fn takes(size: usize, align: usize) -> bool {
        class(size) < CLASSES && align <= GRANULE
    }

    /// Whether a block that holds `size` bytes is exactly as long as one that holds
    /// `other_size`.
    #[inline(always)]
    pub fn same_block(size: usize, other_size: usize) -> bool {
        class(size) == class(other_size)
    }

    /// A block that holds `size` bytes and is aligned to a granule, or null if there is none
    /// to be had (or the pools do not take that size).
    #[inline(always)]
    pub fn alloc(size: usize) -> *mut u8 {
        POOLS.with(|pools| {
            let class = class(size);
            let Some(head) = pools.free.get(class) else {
                return ptr::null_mut();
            };

            let block = head.get();
            if !block.is_null() {
                // SAFETY: a free block holds the address of the one freed before it (or null).
                head.set(unsafe { block.cast::<*mut u8>().read() });

                return block;
            }

            pools.cut((class + 1) * GRANULE)
        })
    }

    /// Recover the owning chunk's full provenance for a pointer previously returned by
    /// [`alloc`].
    #[inline(always)]
    pub fn restore(block: *mut u8) -> *mut u8 {
        POOLS.with(|pools| pools.restore(block))
    }

    /// # Safety
    /// `block` must have come from [`alloc`] with a size of the same class as `size`, and
    /// must not be used again. It may be returned on another thread than the one it came
    /// from because chunks are never given back to the system.
    #[inline(always)]
    pub unsafe fn dealloc(block: *mut u8, size: usize) {
        POOLS.with(|pools| {
            let Some(head) = pools.free.get(class(size)) else {
                return;
            };

            let restored = pools.restore(block);
            let link = if size >= size_of::<*mut u8>() {
                block
            } else {
                restored
            };

            // SAFETY: the block is at least a granule long and aligned to one, and nothing
            // else uses it any more. Writing the link through `block` when the caller's
            // layout already covers a pointer avoids invalidating a `Box` parameter's weak
            // Stacked Borrows protector during drop before its caller returns, while storing
            // the restored pointer recovers the chunk's full provenance for subsequent reuse.
            unsafe { link.cast::<*mut u8>().write(head.get()) };
            head.set(restored);
        })
    }

    impl Pools {
        #[inline(always)]
        fn restore(&self, block: *mut u8) -> *mut u8 {
            let addr = block.addr();
            let base = self.chunk_base.get();
            let len = self.fresh_end.get().addr().wrapping_sub(base.addr());
            if addr.wrapping_sub(base.addr()) < len {
                return base.with_addr(addr);
            }

            restore_from_chunks(block)
        }

        /// Cut a block of `bytes` bytes, a multiple of the granule, from the current chunk.
        #[inline(always)]
        fn cut(&self, bytes: usize) -> *mut u8 {
            let block = self.fresh.get();
            if (self.fresh_end.get() as usize) - (block as usize) < bytes {
                return self.cut_from_new_chunk(bytes);
            }

            self.fresh.set(block.wrapping_add(bytes));

            block
        }

        #[cold]
        #[inline(never)]
        fn cut_from_new_chunk(&self, bytes: usize) -> *mut u8 {
            let size = self.next_chunk.get();
            let Some(used) = CHUNK_HEADER.checked_add(bytes) else {
                return ptr::null_mut();
            };
            if used > size {
                return ptr::null_mut();
            }

            let Ok(layout) = Layout::from_size_align(size, GRANULE) else {
                return ptr::null_mut();
            };

            // SAFETY: a chunk is at least `FIRST_CHUNK` bytes long.
            let chunk = unsafe { System.alloc(layout) };
            if chunk.is_null() {
                return chunk;
            }

            huge_pages::suggest(chunk, size);

            // SAFETY: `chunk` is newly allocated with length `size >= CHUNK_HEADER` and
            // alignment `GRANULE`, and chunks are never given back to the system.
            unsafe { register_chunk(chunk, size) };

            // What is left of the old chunk is too short for this block, but it is a whole
            // number of granules: a block of a smaller size, unless it is empty.
            let rest = self.fresh.get();
            let rest_size = (self.fresh_end.get() as usize) - (rest as usize);
            if let Some(head) = self.free.get(class(rest_size)) {
                // SAFETY: the rest of the chunk is unused, at least a granule long and aligned
                // to one.
                unsafe { rest.cast::<*mut u8>().write(head.get()) };
                head.set(rest);
            }

            self.next_chunk.set((size * 2).min(MAX_CHUNK));
            self.chunk_base.set(chunk);
            self.fresh.set(chunk.wrapping_add(used));
            self.fresh_end.set(chunk.wrapping_add(size));

            chunk.wrapping_add(CHUNK_HEADER)
        }
    }
}

#[cfg(target_os = "linux")]
mod huge_pages {
    use std::ffi::c_void;
    use std::sync::atomic::{AtomicUsize, Ordering};

    /// The size of a transparent huge page on the common configurations; smaller blocks
    /// cannot contain one.
    const HUGE_PAGE: usize = 2 << 20;

    /// The page size of the system, once it has been asked for.
    static PAGE_SIZE: AtomicUsize = AtomicUsize::new(0);

    /// Tell the kernel that the memory of a freshly allocated block may be backed by huge
    /// pages, if the block is large enough for that to matter.
    #[inline]
    pub fn suggest(block: *mut u8, size: usize) {
        if size >= HUGE_PAGE && !block.is_null() {
            suggest_range(block, size);
        }
    }

    #[cold]
    fn suggest_range(block: *mut u8, size: usize) {
        let page_size = match PAGE_SIZE.load(Ordering::Relaxed) {
            0 => {
                // SAFETY: `sysconf` only reads its argument.
                let page_size =
                    usize::try_from(unsafe { libc::sysconf(libc::_SC_PAGESIZE) }).unwrap_or(0);
                if !page_size.is_power_of_two() {
                    return;
                }

                PAGE_SIZE.store(page_size, Ordering::Relaxed);
                page_size
            }
            page_size => page_size,
        };

        // The hint covers every page the block touches. A block this large has its pages
        // (almost) to itself, and a hint that also reaches a neighbour does no harm.
        let start = block as usize & !(page_size - 1);
        let Some(end) = (block as usize)
            .checked_add(size)
            .and_then(|end| end.checked_next_multiple_of(page_size))
        else {
            return;
        };

        // SAFETY: the advice changes how the kernel backs the pages, not what they hold. It
        // is only a hint: failure (for instance on a kernel without huge page support)
        // leaves everything as it was.
        unsafe { libc::madvise(start as *mut c_void, end - start, libc::MADV_HUGEPAGE) };
    }
}

#[cfg(not(target_os = "linux"))]
mod huge_pages {
    #[inline]
    pub fn suggest(_block: *mut u8, _size: usize) {}
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A small deterministic generator, so the tests need no dependency and no seed.
    struct Random(u64);

    impl Random {
        fn next(&mut self) -> u64 {
            self.0 ^= self.0 << 13;
            self.0 ^= self.0 >> 7;
            self.0 ^= self.0 << 17;

            self.0
        }

        fn below(&mut self, bound: usize) -> usize {
            (self.next() % bound as u64) as usize
        }

        /// A size that is usually small and often right at the edge of a size class.
        fn size(&mut self) -> usize {
            match self.below(8) {
                0 => 1 + self.below(4096),
                1 => pool::GRANULE * (1 + self.below(40)),
                2 => pool::GRANULE * (1 + self.below(40)) + 1,
                3 => pool::MAX_SIZE - 1 + self.below(3),
                _ => 1 + self.below(600),
            }
        }
    }

    /// A live block and the byte each of its positions should hold.
    struct Block {
        start: *mut u8,
        layout: Layout,
        seed: u8,
    }

    impl Block {
        fn expected(&self, position: usize) -> u8 {
            self.seed.wrapping_add(position as u8).wrapping_mul(31)
        }

        fn fill(&self, from: usize) {
            for position in from..self.layout.size() {
                // SAFETY: the position lies within the block.
                unsafe { self.start.add(position).write(self.expected(position)) };
            }
        }

        fn check(&self, len: usize) {
            for position in 0..len {
                // SAFETY: the position lies within the block.
                let byte = unsafe { self.start.add(position).read() };
                assert_eq!(
                    byte,
                    self.expected(position),
                    "byte {} of a block",
                    position
                );
            }
        }
    }

    /// Allocate, resize and free blocks at random, checking that each one keeps its content
    /// (and so shares no memory with any other) and is aligned as asked.
    fn churn(seed: u64, rounds: usize) {
        let mut random = Random(seed);
        let mut blocks: Vec<Block> = Vec::new();

        for round in 0..rounds {
            match random.below(if blocks.len() > 400 { 6 } else { 4 }) {
                0 | 1 => {
                    let align = 1 << random.below(7);
                    let layout = Layout::from_size_align(random.size(), align).unwrap();
                    let zeroed = random.below(4) == 0;

                    // SAFETY: the layout has a non-zero size.
                    let start = unsafe {
                        if zeroed {
                            Allocator.alloc_zeroed(layout)
                        } else {
                            Allocator.alloc(layout)
                        }
                    };
                    assert!(!start.is_null());
                    assert_eq!(start as usize % align, 0);

                    if zeroed {
                        for position in 0..layout.size() {
                            // SAFETY: the position lies within the block.
                            assert_eq!(unsafe { start.add(position).read() }, 0);
                        }
                    }

                    let block = Block {
                        start,
                        layout,
                        seed: round as u8,
                    };
                    block.fill(0);
                    blocks.push(block);
                }
                2 if !blocks.is_empty() => {
                    let index = random.below(blocks.len());
                    let block = &mut blocks[index];
                    let old_size = block.layout.size();
                    let new_size = random.size();

                    // SAFETY: the block is live and was allocated with this layout.
                    let start = unsafe { Allocator.realloc(block.start, block.layout, new_size) };
                    assert!(!start.is_null());
                    assert_eq!(start as usize % block.layout.align(), 0);

                    block.start = start;
                    block.layout = Layout::from_size_align(new_size, block.layout.align()).unwrap();
                    block.check(old_size.min(new_size));
                    block.fill(old_size.min(new_size));
                }
                _ if !blocks.is_empty() => {
                    let block = blocks.swap_remove(random.below(blocks.len()));
                    block.check(block.layout.size());

                    // SAFETY: the block is live and was allocated with this layout.
                    unsafe { Allocator.dealloc(block.start, block.layout) };
                }
                _ => {}
            }
        }

        for block in blocks {
            block.check(block.layout.size());

            // SAFETY: the block is live and was allocated with this layout.
            unsafe { Allocator.dealloc(block.start, block.layout) };
        }
    }

    #[test]
    fn blocks_keep_their_content() {
        churn(0x9E37_79B9_7F4A_7C15, 200_000);
    }

    #[test]
    fn threads_have_pools_of_their_own() {
        let threads: Vec<_> = (1..=4u64)
            .map(|thread| std::thread::spawn(move || churn(thread * 0x2545_F491_4F6C_DD1D, 50_000)))
            .collect();

        for thread in threads {
            thread.join().unwrap();
        }
    }

    #[test]
    fn a_block_may_be_freed_on_another_thread() {
        let boxes: Vec<Box<[u64; 5]>> = (0..10_000).map(|value| Box::new([value; 5])).collect();

        let sum = std::thread::spawn(move || boxes.iter().map(|values| values[4]).sum::<u64>())
            .join()
            .unwrap();
        assert_eq!(sum, 9_999 * 10_000 / 2);

        // Blocks of that size are still to be had here, and are distinct.
        let again: Vec<Box<[u64; 5]>> = (0..10_000).map(|value| Box::new([value; 5])).collect();
        assert!(
            again
                .iter()
                .enumerate()
                .all(|(value, values)| values[0] == value as u64)
        );
    }

    #[test]
    fn a_freed_block_is_the_next_of_its_size() {
        let layout = Layout::from_size_align(40, 8).unwrap();

        // SAFETY: the layout has a non-zero size, and each block is freed once, with it.
        unsafe {
            let first = Allocator.alloc(layout);
            let second = Allocator.alloc(layout);
            assert_ne!(first, second);

            Allocator.dealloc(first, layout);
            assert_eq!(
                Allocator.alloc(Layout::from_size_align(33, 1).unwrap()),
                first
            );

            Allocator.dealloc(first, layout);
            Allocator.dealloc(second, layout);
        }
    }

    #[test]
    fn growing_within_a_block_does_not_move_it() {
        let layout = Layout::from_size_align(17, 1).unwrap();

        // SAFETY: the layout has a non-zero size; the block is resized and freed with the
        // layout it has at the time.
        unsafe {
            let block = Allocator.alloc(layout);
            assert_eq!(Allocator.realloc(block, layout, 32), block);

            let grown = Layout::from_size_align(32, 1).unwrap();
            let moved = Allocator.realloc(block, grown, 33);
            assert_ne!(moved, block);

            Allocator.dealloc(moved, Layout::from_size_align(33, 1).unwrap());
        }
    }

    #[test]
    fn reusing_a_block_for_a_larger_size_restores_provenance() {
        struct SendPtr(*mut u8);

        // SAFETY: ownership of the unaliased allocation moves across threads once.
        unsafe impl Send for SendPtr {}

        let small = Layout::from_size_align(56, 8).unwrap();
        let full = Layout::from_size_align(64, 8).unwrap();

        // Same-thread reuse after retagging down to 56 bytes inside a 64-byte slot.
        unsafe {
            let raw = Allocator.alloc(small);
            let narrowed: *mut u8 = (&mut *raw.cast::<[u8; 56]>()).as_mut_ptr();
            narrowed.write_bytes(0xAA, 56);
            Allocator.dealloc(narrowed, small);

            let reused = Allocator.alloc(full);
            assert_eq!(reused.addr(), raw.addr());
            reused.write_bytes(0xBB, 64);
            assert_eq!(reused.add(63).read(), 0xBB);
            Allocator.dealloc(reused, full);
        }

        // Cross-thread reuse exercises the global chunk list fallback.
        unsafe {
            let raw = Allocator.alloc(small);
            let narrowed: *mut u8 = (&mut *raw.cast::<[u8; 56]>()).as_mut_ptr();
            narrowed.write_bytes(0xCC, 56);
            let sent = SendPtr(narrowed);

            std::thread::spawn(move || {
                let ptr = sent;
                Allocator.dealloc(ptr.0, small);

                let reused = Allocator.alloc(full);
                reused.write_bytes(0xDD, 64);
                assert_eq!(reused.add(63).read(), 0xDD);
                Allocator.dealloc(reused, full);
            })
            .join()
            .unwrap();
        }
    }

    #[test]
    fn growing_a_retagged_block_within_its_class_restores_provenance() {
        let small = Layout::from_size_align(40, 8).unwrap();
        let full = Layout::from_size_align(48, 8).unwrap();

        unsafe {
            let raw = Allocator.alloc(small);
            let narrowed: *mut u8 = (&mut *raw.cast::<[u8; 40]>()).as_mut_ptr();
            narrowed.write_bytes(0x5A, 40);

            let grown = Allocator.realloc(narrowed, small, full.size());
            assert_eq!(grown.addr(), raw.addr());
            assert_eq!(grown.add(39).read(), 0x5A);
            grown.add(40).write_bytes(0xA5, 8);
            assert_eq!(grown.add(47).read(), 0xA5);

            Allocator.dealloc(grown, full);
        }
    }
}
