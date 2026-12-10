use crate::BytesPerPixel;

// This code path is used on non-x86_64 architectures but we allow dead code
// for the test module to be able to access it.
#[allow(dead_code)]
pub(super) fn filter_paeth(a: u8, b: u8, c: u8) -> u8 {
    // On ARM this algorithm performs much better than the one above adapted from stb,
    // and this is the better-studied algorithm we've always used here,
    // so we default to it on all non-x86 platforms.
    let pa = (i16::from(b) - i16::from(c)).abs();
    let pb = (i16::from(a) - i16::from(c)).abs();
    let pc = ((i16::from(a) - i16::from(c)) + (i16::from(b) - i16::from(c))).abs();

    let mut out = a;
    let mut min = pa;

    if pb < min {
        min = pb;
        out = b;
    }
    if pc < min {
        out = c;
    }

    out
}

pub(super) fn filter_paeth_stbi(a: i16, b: i16, c: i16) -> u8 {
    // Decoding optimizes better with this algorithm than with `filter_paeth`
    //
    // This formulation looks very different from the reference in the PNG spec, but is
    // actually equivalent and has favorable data dependencies and admits straightforward
    // generation of branch-free code, which helps performance significantly.
    //
    // Adapted from public domain PNG implementation:
    // https://github.com/nothings/stb/blob/5c205738c191bcb0abc65c4febfa9bd25ff35234/stb_image.h#L4657-L4668
    let thresh = c * 3 - (a + b);
    let lo = a.min(b);
    let hi = a.max(b);
    let t0 = if hi <= thresh { lo } else { c };
    let t1 = if thresh <= lo { hi } else { t0 };
    t1 as u8
}

pub(super) fn filter_paeth_fpnge(a: u8, b: u8, c: u8) -> u8 {
    // This is an optimized version of the paeth filter from the PNG specification, proposed by
    // Luca Versari for [FPNGE](https://www.lucaversari.it/FJXL_and_FPNGE.pdf). It operates
    // entirely on unsigned 8-bit quantities, making it more conducive to vectorization.
    //
    //     p = a + b - c
    //     pa = |p - a| = |a + b - c - a| = |b - c| = max(b, c) - min(b, c)
    //     pb = |p - b| = |a + b - c - b| = |a - c| = max(a, c) - min(a, c)
    //     pc = |p - c| = |a + b - c - c| = |(b - c) + (a - c)| = ...
    //
    // Further optimizing the calculation of `pc` a bit tricker. However, notice that:
    //
    //        a > c && b > c
    //    ==> (a - c) > 0 && (b - c) > 0
    //    ==> pc > (a - c) && pc > (b - c)
    //    ==> pc > |a - c| && pc > |b - c|
    //    ==> pc > pb && pc > pa
    //
    // Meaning that if `c` is smaller than `a` and `b`, the value of `pc` is irrelevant. Similar
    // reasoning applies if `c` is larger than the other two inputs. Assuming that `c >= b` and
    // `c <= b` or vice versa:
    //
    //     pc = ||b - c| - |a - c|| =  |pa - pb| = max(pa, pb) - min(pa, pb)
    //
    let pa = b.max(c) - c.min(b);
    let pb = a.max(c) - c.min(a);
    let pc = if (a < c) == (c < b) {
        pa.max(pb) - pa.min(pb)
    } else {
        255
    };

    if pa <= pb && pa <= pc {
        a
    } else if pb <= pc {
        b
    } else {
        c
    }
}

/// Precomputes the `(b, c, cur)`-only interval thresholds and pre-added candidates
/// `(lo, hi, mid, vlo_next, vhi_next)` for `paeth_interval_step`, keeping `(b, c)`
/// arithmetic and `+ cur` off the loop-carried `a` chain. Equivalence with `filter_paeth`
/// is checked exhaustively in `paeth_impls_are_equivalent`.
#[cfg(any(target_arch = "aarch64", test))]
#[inline(always)]
fn paeth_interval_prep(b: i16, c: i16, cur: i16) -> (i16, i16, i16, i16, i16) {
    let k_b = 3 * c - b;
    let k_a = k_b - b;
    let b_gt_c = b > c;
    let lo = b.min(k_a);
    let hi = b.max(k_a);
    let mid = (k_b + if b_gt_c { -1 } else { 0 }) >> 1;
    let b_next = (b + cur) & 0xff;
    let c_next = (c + cur) & 0xff;
    let vlo_next = if b_gt_c { c_next } else { b_next };
    let vhi_next = if b_gt_c { b_next } else { c_next };
    (lo, hi, mid, vlo_next, vhi_next)
}

/// Applies the precomputed `(b, c, cur)` thresholds to `a`, returning
/// `(filter_paeth(a, b, c) + cur) & 0xff`.
#[cfg(any(target_arch = "aarch64", test))]
#[inline(always)]
fn paeth_interval_step(
    a: i16,
    cur: i16,
    lo: i16,
    hi: i16,
    mid: i16,
    vlo_next: i16,
    vhi_next: i16,
) -> i16 {
    let a_next = (a + cur) & 0xff;
    let in_bc = (a > lo) & (a < hi);
    let bc_next = if a > mid { vhi_next } else { vlo_next };
    if in_bc {
        bc_next
    } else {
        a_next
    }
}

#[cfg(target_arch = "aarch64")]
mod paeth_aarch64 {
    use super::{filter_paeth, paeth_interval_prep, paeth_interval_step};

    /// Software-pipelined 4-lane body for 3bpp Paeth rows with `n >= 9` (`n % 3 == 0`).
    /// Processes pixels `0 .. n/3 - 1`, writing 4 bytes per pixel (lane 3 overwrites the next
    /// pixel's byte 0, which is read before the write; the penultimate pixel overwrites
    /// `curr[n - 3]`, whose original byte is returned for the final pixel).
    #[inline(never)]
    fn unfilter_paeth3_swpipe_body(prev: &[u8], curr: &mut [u8]) -> u8 {
        let orig3 = curr[3];
        let mut a = [
            curr[0].wrapping_add(prev[0]) as i16,
            curr[1].wrapping_add(prev[1]) as i16,
            curr[2].wrapping_add(prev[2]) as i16,
            curr[3].wrapping_add(prev[3]) as i16,
        ];
        curr[0] = a[0] as u8;
        curr[1] = a[1] as u8;
        curr[2] = a[2] as u8;
        curr[3] = a[3] as u8;

        let mut c = [
            prev[0] as i16,
            prev[1] as i16,
            prev[2] as i16,
            prev[3] as i16,
        ];
        let b1 = [
            prev[3] as i16,
            prev[4] as i16,
            prev[5] as i16,
            prev[6] as i16,
        ];
        let mut cur = [orig3 as i16, curr[4] as i16, curr[5] as i16, curr[6] as i16];
        let p0 = paeth_interval_prep(b1[0], c[0], cur[0]);
        let p1 = paeth_interval_prep(b1[1], c[1], cur[1]);
        let p2 = paeth_interval_prep(b1[2], c[2], cur[2]);
        let p3 = paeth_interval_prep(b1[3], c[3], cur[3]);
        let mut lo = [p0.0, p1.0, p2.0, p3.0];
        let mut hi = [p0.1, p1.1, p2.1, p3.1];
        let mut mid = [p0.2, p1.2, p2.2, p3.2];
        let mut vlo = [p0.3, p1.3, p2.3, p3.3];
        let mut vhi = [p0.4, p1.4, p2.4, p3.4];
        c = b1;

        let mut prev_tail = &prev[6..];
        let mut curr_tail = &mut curr[3..];
        while let ([p0, p1, p2, p3, ..], [c0, c1, c2, c3, c4, c5, c6, ..]) =
            (prev_tail, &mut *curr_tail)
        {
            let b_nxt = [*p0 as i16, *p1 as i16, *p2 as i16, *p3 as i16];
            let cur_nxt = [*c3 as i16, *c4 as i16, *c5 as i16, *c6 as i16];
            let q0 = paeth_interval_prep(b_nxt[0], c[0], cur_nxt[0]);
            let q1 = paeth_interval_prep(b_nxt[1], c[1], cur_nxt[1]);
            let q2 = paeth_interval_prep(b_nxt[2], c[2], cur_nxt[2]);
            let q3 = paeth_interval_prep(b_nxt[3], c[3], cur_nxt[3]);

            let out = [
                paeth_interval_step(a[0], cur[0], lo[0], hi[0], mid[0], vlo[0], vhi[0]),
                paeth_interval_step(a[1], cur[1], lo[1], hi[1], mid[1], vlo[1], vhi[1]),
                paeth_interval_step(a[2], cur[2], lo[2], hi[2], mid[2], vlo[2], vhi[2]),
                paeth_interval_step(a[3], cur[3], lo[3], hi[3], mid[3], vlo[3], vhi[3]),
            ];
            *c0 = out[0] as u8;
            *c1 = out[1] as u8;
            *c2 = out[2] as u8;
            *c3 = out[3] as u8;

            a = out;
            c = b_nxt;
            cur = cur_nxt;
            lo = [q0.0, q1.0, q2.0, q3.0];
            hi = [q0.1, q1.1, q2.1, q3.1];
            mid = [q0.2, q1.2, q2.2, q3.2];
            vlo = [q0.3, q1.3, q2.3, q3.3];
            vhi = [q0.4, q1.4, q2.4, q3.4];
            prev_tail = &prev_tail[3..];
            curr_tail = &mut curr_tail[3..];
        }

        let saved_last0 = curr_tail[3];
        let out = [
            paeth_interval_step(a[0], cur[0], lo[0], hi[0], mid[0], vlo[0], vhi[0]),
            paeth_interval_step(a[1], cur[1], lo[1], hi[1], mid[1], vlo[1], vhi[1]),
            paeth_interval_step(a[2], cur[2], lo[2], hi[2], mid[2], vlo[2], vhi[2]),
            paeth_interval_step(a[3], cur[3], lo[3], hi[3], mid[3], vlo[3], vhi[3]),
        ];
        curr_tail[0] = out[0] as u8;
        curr_tail[1] = out[1] as u8;
        curr_tail[2] = out[2] as u8;
        curr_tail[3] = out[3] as u8;
        saved_last0
    }

    #[inline(never)]
    pub(super) fn unfilter_paeth3_swpipe(previous: &[u8], current: &mut [u8]) {
        let n = current.len().min(previous.len()) / 3 * 3;
        let prev = &previous[..n];
        let curr = &mut current[..n];
        if n >= 9 {
            let last_c0 = unfilter_paeth3_swpipe_body(prev, curr);
            let i = n - 3;
            curr[i] = last_c0.wrapping_add(filter_paeth(curr[i - 3], prev[i], prev[i - 3]));
            curr[i + 1] =
                curr[i + 1].wrapping_add(filter_paeth(curr[i - 2], prev[i + 1], prev[i - 2]));
            curr[i + 2] =
                curr[i + 2].wrapping_add(filter_paeth(curr[i - 1], prev[i + 2], prev[i - 1]));
        }
    }

    #[inline(never)]
    pub(super) fn unfilter_paeth4_swpipe(previous: &[u8], current: &mut [u8]) {
        let n = current.len().min(previous.len()) & !3;
        if n == 0 {
            return;
        }
        let prev = &previous[..n];
        let curr = &mut current[..n];
        let mut a = [
            curr[0].wrapping_add(prev[0]) as i16,
            curr[1].wrapping_add(prev[1]) as i16,
            curr[2].wrapping_add(prev[2]) as i16,
            curr[3].wrapping_add(prev[3]) as i16,
        ];
        curr[0] = a[0] as u8;
        curr[1] = a[1] as u8;
        curr[2] = a[2] as u8;
        curr[3] = a[3] as u8;
        if n < 8 {
            return;
        }

        let mut c = [
            prev[0] as i16,
            prev[1] as i16,
            prev[2] as i16,
            prev[3] as i16,
        ];
        let b1 = [
            prev[4] as i16,
            prev[5] as i16,
            prev[6] as i16,
            prev[7] as i16,
        ];
        let mut cur = [
            curr[4] as i16,
            curr[5] as i16,
            curr[6] as i16,
            curr[7] as i16,
        ];
        let p0 = paeth_interval_prep(b1[0], c[0], cur[0]);
        let p1 = paeth_interval_prep(b1[1], c[1], cur[1]);
        let p2 = paeth_interval_prep(b1[2], c[2], cur[2]);
        let p3 = paeth_interval_prep(b1[3], c[3], cur[3]);
        let mut lo = [p0.0, p1.0, p2.0, p3.0];
        let mut hi = [p0.1, p1.1, p2.1, p3.1];
        let mut mid = [p0.2, p1.2, p2.2, p3.2];
        let mut vlo = [p0.3, p1.3, p2.3, p3.3];
        let mut vhi = [p0.4, p1.4, p2.4, p3.4];
        c = b1;

        let mut prev_tail = &prev[8..];
        let mut curr_tail = &mut curr[4..];
        while let ([p0, p1, p2, p3, p_rest @ ..], [c0, c1, c2, c3, c4, c5, c6, c7, ..]) =
            (prev_tail, &mut *curr_tail)
        {
            let b_nxt = [*p0 as i16, *p1 as i16, *p2 as i16, *p3 as i16];
            let cur_nxt = [*c4 as i16, *c5 as i16, *c6 as i16, *c7 as i16];
            let q0 = paeth_interval_prep(b_nxt[0], c[0], cur_nxt[0]);
            let q1 = paeth_interval_prep(b_nxt[1], c[1], cur_nxt[1]);
            let q2 = paeth_interval_prep(b_nxt[2], c[2], cur_nxt[2]);
            let q3 = paeth_interval_prep(b_nxt[3], c[3], cur_nxt[3]);

            let out = [
                paeth_interval_step(a[0], cur[0], lo[0], hi[0], mid[0], vlo[0], vhi[0]),
                paeth_interval_step(a[1], cur[1], lo[1], hi[1], mid[1], vlo[1], vhi[1]),
                paeth_interval_step(a[2], cur[2], lo[2], hi[2], mid[2], vlo[2], vhi[2]),
                paeth_interval_step(a[3], cur[3], lo[3], hi[3], mid[3], vlo[3], vhi[3]),
            ];
            *c0 = out[0] as u8;
            *c1 = out[1] as u8;
            *c2 = out[2] as u8;
            *c3 = out[3] as u8;

            a = out;
            c = b_nxt;
            cur = cur_nxt;
            lo = [q0.0, q1.0, q2.0, q3.0];
            hi = [q0.1, q1.1, q2.1, q3.1];
            mid = [q0.2, q1.2, q2.2, q3.2];
            vlo = [q0.3, q1.3, q2.3, q3.3];
            vhi = [q0.4, q1.4, q2.4, q3.4];
            prev_tail = p_rest;
            curr_tail = &mut curr_tail[4..];
        }

        let out = [
            paeth_interval_step(a[0], cur[0], lo[0], hi[0], mid[0], vlo[0], vhi[0]),
            paeth_interval_step(a[1], cur[1], lo[1], hi[1], mid[1], vlo[1], vhi[1]),
            paeth_interval_step(a[2], cur[2], lo[2], hi[2], mid[2], vlo[2], vhi[2]),
            paeth_interval_step(a[3], cur[3], lo[3], hi[3], mid[3], vlo[3], vhi[3]),
        ];
        curr_tail[0] = out[0] as u8;
        curr_tail[1] = out[1] as u8;
        curr_tail[2] = out[2] as u8;
        curr_tail[3] = out[3] as u8;
    }
}

#[allow(unreachable_code)]
#[cfg(not(target_arch = "x86_64"))]
pub(super) fn unfilter(tbpp: BytesPerPixel, previous: &[u8], current: &mut [u8]) {
    // Paeth filter pixels:
    // C B D
    // A X
    match tbpp {
        BytesPerPixel::One => {
            let mut a_bpp = [0; 1];
            let mut c_bpp = [0; 1];
            for (chunk, b_bpp) in current.chunks_exact_mut(1).zip(previous.chunks_exact(1)) {
                let new_chunk = [chunk[0].wrapping_add(filter_paeth(a_bpp[0], b_bpp[0], c_bpp[0]))];
                *TryInto::<&mut [u8; 1]>::try_into(chunk).unwrap() = new_chunk;
                a_bpp = new_chunk;
                c_bpp = b_bpp.try_into().unwrap();
            }
        }
        BytesPerPixel::Two => {
            let mut a_bpp = [0; 2];
            let mut c_bpp = [0; 2];
            for (chunk, b_bpp) in current.chunks_exact_mut(2).zip(previous.chunks_exact(2)) {
                let new_chunk = [
                    chunk[0].wrapping_add(filter_paeth(a_bpp[0], b_bpp[0], c_bpp[0])),
                    chunk[1].wrapping_add(filter_paeth(a_bpp[1], b_bpp[1], c_bpp[1])),
                ];
                *TryInto::<&mut [u8; 2]>::try_into(chunk).unwrap() = new_chunk;
                a_bpp = new_chunk;
                c_bpp = b_bpp.try_into().unwrap();
            }
        }
        BytesPerPixel::Three => {
            #[cfg(all(feature = "unstable", not(target_vendor = "apple")))]
            {
                super::simd::paeth_unfilter_3bpp(current, previous);
                return;
            }
            #[cfg(target_arch = "aarch64")]
            {
                let n = current.len().min(previous.len());
                if n >= 15 {
                    paeth_aarch64::unfilter_paeth3_swpipe(previous, current);
                    return;
                }
                let mut a_bpp = [0; 3];
                let mut c_bpp = [0; 3];
                // Unrolled per channel: `for i in 0..3` is 33-52% slower at 2-4 px on Neoverse-V2.
                for (c, p) in current[..n]
                    .chunks_exact_mut(3)
                    .zip(previous[..n].chunks_exact(3))
                {
                    c[0] = c[0].wrapping_add(filter_paeth(a_bpp[0], p[0], c_bpp[0]));
                    c[1] = c[1].wrapping_add(filter_paeth(a_bpp[1], p[1], c_bpp[1]));
                    c[2] = c[2].wrapping_add(filter_paeth(a_bpp[2], p[2], c_bpp[2]));
                    a_bpp = [c[0], c[1], c[2]];
                    c_bpp = [p[0], p[1], p[2]];
                }
                return;
            }
            let mut a_bpp = [0; 3];
            let mut c_bpp = [0; 3];

            let mut previous = &previous[..previous.len() / 3 * 3];
            let current_len = current.len();
            let mut current = &mut current[..current_len / 3 * 3];

            while let ([c0, c1, c2, c_rest @ ..], [p0, p1, p2, p_rest @ ..]) = (current, previous) {
                current = c_rest;
                previous = p_rest;

                *c0 = c0.wrapping_add(filter_paeth(a_bpp[0], *p0, c_bpp[0]));
                *c1 = c1.wrapping_add(filter_paeth(a_bpp[1], *p1, c_bpp[1]));
                *c2 = c2.wrapping_add(filter_paeth(a_bpp[2], *p2, c_bpp[2]));

                a_bpp = [*c0, *c1, *c2];
                c_bpp = [*p0, *p1, *p2];
            }
        }
        BytesPerPixel::Four => {
            #[cfg(feature = "unstable")]
            {
                super::simd::paeth_unfilter_4bpp(current, previous);
                return;
            }
            #[cfg(target_arch = "aarch64")]
            {
                let n = current.len().min(previous.len());
                if n >= 36 {
                    paeth_aarch64::unfilter_paeth4_swpipe(previous, current);
                    return;
                }
                // Rows under 9 px keep a scalar loop: `unfilter_paeth4_swpipe` is slower on them on
                // Apple M4. The loop is written twice (1-2 px here, 3-8 px below) because one
                // shared loop decodes images 7-8 px wide up to 12% slower than the portable loop on
                // M4 (rustc 1.99.1 and 1.100.1).
                if n < 12 {
                    let mut a_bpp = [0; 4];
                    let mut c_bpp = [0; 4];
                    for (c, p) in current[..n]
                        .chunks_exact_mut(4)
                        .zip(previous[..n].chunks_exact(4))
                    {
                        c[0] = c[0].wrapping_add(filter_paeth(a_bpp[0], p[0], c_bpp[0]));
                        c[1] = c[1].wrapping_add(filter_paeth(a_bpp[1], p[1], c_bpp[1]));
                        c[2] = c[2].wrapping_add(filter_paeth(a_bpp[2], p[2], c_bpp[2]));
                        c[3] = c[3].wrapping_add(filter_paeth(a_bpp[3], p[3], c_bpp[3]));
                        a_bpp = [c[0], c[1], c[2], c[3]];
                        c_bpp = [p[0], p[1], p[2], p[3]];
                    }
                    return;
                }
                let mut a_bpp = [0; 4];
                let mut c_bpp = [0; 4];
                for (c, p) in current[..n]
                    .chunks_exact_mut(4)
                    .zip(previous[..n].chunks_exact(4))
                {
                    c[0] = c[0].wrapping_add(filter_paeth(a_bpp[0], p[0], c_bpp[0]));
                    c[1] = c[1].wrapping_add(filter_paeth(a_bpp[1], p[1], c_bpp[1]));
                    c[2] = c[2].wrapping_add(filter_paeth(a_bpp[2], p[2], c_bpp[2]));
                    c[3] = c[3].wrapping_add(filter_paeth(a_bpp[3], p[3], c_bpp[3]));
                    a_bpp = [c[0], c[1], c[2], c[3]];
                    c_bpp = [p[0], p[1], p[2], p[3]];
                }
                return;
            }

            let mut a_bpp = [0; 4];
            let mut c_bpp = [0; 4];

            let mut previous = &previous[..previous.len() & !3];
            let current_len = current.len();
            let mut current = &mut current[..current_len & !3];

            while let ([c0, c1, c2, c3, c_rest @ ..], [p0, p1, p2, p3, p_rest @ ..]) =
                (current, previous)
            {
                current = c_rest;
                previous = p_rest;

                *c0 = c0.wrapping_add(filter_paeth(a_bpp[0], *p0, c_bpp[0]));
                *c1 = c1.wrapping_add(filter_paeth(a_bpp[1], *p1, c_bpp[1]));
                *c2 = c2.wrapping_add(filter_paeth(a_bpp[2], *p2, c_bpp[2]));
                *c3 = c3.wrapping_add(filter_paeth(a_bpp[3], *p3, c_bpp[3]));

                a_bpp = [*c0, *c1, *c2, *c3];
                c_bpp = [*p0, *p1, *p2, *p3];
            }
        }
        BytesPerPixel::Six => {
            let mut a_bpp = [0; 6];
            let mut c_bpp = [0; 6];
            for (chunk, b_bpp) in current.chunks_exact_mut(6).zip(previous.chunks_exact(6)) {
                let new_chunk = [
                    chunk[0].wrapping_add(filter_paeth(a_bpp[0], b_bpp[0], c_bpp[0])),
                    chunk[1].wrapping_add(filter_paeth(a_bpp[1], b_bpp[1], c_bpp[1])),
                    chunk[2].wrapping_add(filter_paeth(a_bpp[2], b_bpp[2], c_bpp[2])),
                    chunk[3].wrapping_add(filter_paeth(a_bpp[3], b_bpp[3], c_bpp[3])),
                    chunk[4].wrapping_add(filter_paeth(a_bpp[4], b_bpp[4], c_bpp[4])),
                    chunk[5].wrapping_add(filter_paeth(a_bpp[5], b_bpp[5], c_bpp[5])),
                ];
                *TryInto::<&mut [u8; 6]>::try_into(chunk).unwrap() = new_chunk;
                a_bpp = new_chunk;
                c_bpp = b_bpp.try_into().unwrap();
            }
        }
        BytesPerPixel::Eight => {
            let mut a_bpp = [0; 8];
            let mut c_bpp = [0; 8];
            for (chunk, b_bpp) in current.chunks_exact_mut(8).zip(previous.chunks_exact(8)) {
                let new_chunk = [
                    chunk[0].wrapping_add(filter_paeth(a_bpp[0], b_bpp[0], c_bpp[0])),
                    chunk[1].wrapping_add(filter_paeth(a_bpp[1], b_bpp[1], c_bpp[1])),
                    chunk[2].wrapping_add(filter_paeth(a_bpp[2], b_bpp[2], c_bpp[2])),
                    chunk[3].wrapping_add(filter_paeth(a_bpp[3], b_bpp[3], c_bpp[3])),
                    chunk[4].wrapping_add(filter_paeth(a_bpp[4], b_bpp[4], c_bpp[4])),
                    chunk[5].wrapping_add(filter_paeth(a_bpp[5], b_bpp[5], c_bpp[5])),
                    chunk[6].wrapping_add(filter_paeth(a_bpp[6], b_bpp[6], c_bpp[6])),
                    chunk[7].wrapping_add(filter_paeth(a_bpp[7], b_bpp[7], c_bpp[7])),
                ];
                *TryInto::<&mut [u8; 8]>::try_into(chunk).unwrap() = new_chunk;
                a_bpp = new_chunk;
                c_bpp = b_bpp.try_into().unwrap();
            }
        }
    }
}

/// The x86_64 functions avoid casting between u8xN and i16xN SIMD
/// representations when possible by maintaining [i16; BPP] arrays
/// between iterations instead of [u8; BPP].
#[allow(unreachable_code)]
#[cfg(target_arch = "x86_64")]
pub(super) fn unfilter(tbpp: BytesPerPixel, previous: &[u8], current: &mut [u8]) {
    // Paeth filter pixels:
    // C B D
    // A X
    match tbpp {
        BytesPerPixel::One => {
            const BPP: usize = 1;
            let mut a_bpp = [0; BPP];
            let mut c_bpp = [0; BPP];

            for (c, p) in current
                .chunks_exact_mut(BPP)
                .zip(previous.chunks_exact(BPP))
            {
                for i in 0..BPP {
                    c[i] = c[i].wrapping_add(filter_paeth_stbi(a_bpp[i], p[i] as i16, c_bpp[i]));
                }

                a_bpp = [c[0] as i16];
                c_bpp = [p[0] as i16];
            }
        }
        BytesPerPixel::Two => {
            const BPP: usize = 2;
            let mut a_bpp = [0; BPP];
            let mut c_bpp = [0; BPP];

            for (c, p) in current
                .chunks_exact_mut(BPP)
                .zip(previous.chunks_exact(BPP))
            {
                for i in 0..BPP {
                    c[i] = c[i].wrapping_add(filter_paeth_stbi(a_bpp[i], p[i] as i16, c_bpp[i]));
                }

                a_bpp = [c[0] as i16, c[1] as i16];
                c_bpp = [p[0] as i16, p[1] as i16];
            }
        }
        BytesPerPixel::Three => {
            const BPP: usize = 3;
            let mut a_bpp = [0; BPP];
            let mut c_bpp = [0; BPP];

            for (c, p) in current
                .chunks_exact_mut(BPP)
                .zip(previous.chunks_exact(BPP))
            {
                for i in 0..BPP {
                    c[i] = c[i].wrapping_add(filter_paeth_stbi(a_bpp[i], p[i] as i16, c_bpp[i]));
                }

                a_bpp = [c[0] as i16, c[1] as i16, c[2] as i16];
                c_bpp = [p[0] as i16, p[1] as i16, p[2] as i16];
            }
        }
        BytesPerPixel::Four => {
            const BPP: usize = 4;
            let mut a_bpp = [0; BPP];
            let mut c_bpp = [0; BPP];

            for (c, p) in current
                .chunks_exact_mut(BPP)
                .zip(previous.chunks_exact(BPP))
            {
                for i in 0..BPP {
                    c[i] = c[i].wrapping_add(filter_paeth_stbi(a_bpp[i], p[i] as i16, c_bpp[i]));
                }

                a_bpp = [c[0] as i16, c[1] as i16, c[2] as i16, c[3] as i16];
                c_bpp = [p[0] as i16, p[1] as i16, p[2] as i16, p[3] as i16];
            }
        }
        BytesPerPixel::Six => {
            const BPP: usize = 6;
            let mut a_bpp = [0; BPP];
            let mut c_bpp = [0; BPP];

            for (c, p) in current
                .chunks_exact_mut(BPP)
                .zip(previous.chunks_exact(BPP))
            {
                for i in 0..BPP {
                    c[i] = c[i].wrapping_add(filter_paeth_stbi(a_bpp[i], p[i] as i16, c_bpp[i]));
                }

                a_bpp = [
                    c[0] as i16,
                    c[1] as i16,
                    c[2] as i16,
                    c[3] as i16,
                    c[4] as i16,
                    c[5] as i16,
                ];
                c_bpp = [
                    p[0] as i16,
                    p[1] as i16,
                    p[2] as i16,
                    p[3] as i16,
                    p[4] as i16,
                    p[5] as i16,
                ];
            }
        }
        BytesPerPixel::Eight => {
            const BPP: usize = 8;
            let mut a_bpp = [0; BPP];
            let mut c_bpp = [0; BPP];

            for (c, p) in current
                .chunks_exact_mut(BPP)
                .zip(previous.chunks_exact(BPP))
            {
                for i in 0..BPP {
                    c[i] = c[i].wrapping_add(filter_paeth_stbi(a_bpp[i], p[i] as i16, c_bpp[i]));
                }

                a_bpp = [
                    c[0] as i16,
                    c[1] as i16,
                    c[2] as i16,
                    c[3] as i16,
                    c[4] as i16,
                    c[5] as i16,
                    c[6] as i16,
                    c[7] as i16,
                ];
                c_bpp = [
                    p[0] as i16,
                    p[1] as i16,
                    p[2] as i16,
                    p[3] as i16,
                    p[4] as i16,
                    p[5] as i16,
                    p[6] as i16,
                    p[7] as i16,
                ];
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    #[ignore] // takes ~20s without optimizations
    fn paeth_impls_are_equivalent() {
        for a in 0..=255 {
            for b in 0..=255 {
                for c in 0..=255 {
                    let baseline = filter_paeth(a, b, c);
                    let fpnge = filter_paeth_fpnge(a, b, c);
                    let stbi = filter_paeth_stbi(a as i16, b as i16, c as i16);

                    assert_eq!(baseline, fpnge);
                    assert_eq!(baseline, stbi);
                    let (lo, hi, mid, vlo, vhi) =
                        paeth_interval_prep(i16::from(b), i16::from(c), 0);
                    assert_eq!(
                        i16::from(baseline),
                        paeth_interval_step(i16::from(a), 0, lo, hi, mid, vlo, vhi)
                    );
                    // Selection is independent of `cur`; exercise mod-256 wrap-around.
                    let cur = a ^ b ^ c;
                    let (lo2, hi2, mid2, vlo2, vhi2) =
                        paeth_interval_prep(i16::from(b), i16::from(c), i16::from(cur));
                    assert_eq!(
                        i16::from(baseline.wrapping_add(cur)),
                        paeth_interval_step(
                            i16::from(a),
                            i16::from(cur),
                            lo2,
                            hi2,
                            mid2,
                            vlo2,
                            vhi2
                        )
                    );
                }
            }
        }
    }

    fn unfilter_reference(bpp: usize, previous: &[u8], current: &mut [u8]) {
        let n = current.len().min(previous.len()) / bpp * bpp;
        let mut a = [0u8; 4];
        let mut c = [0u8; 4];
        let mut i = 0;
        while i < n {
            for ch in 0..bpp {
                let p = filter_paeth(a[ch], previous[i + ch], c[ch]);
                current[i + ch] = current[i + ch].wrapping_add(p);
                a[ch] = current[i + ch];
                c[ch] = previous[i + ch];
            }
            i += bpp;
        }
    }

    #[test]
    fn paeth_unfilter_3bpp_and_4bpp_matches_reference() {
        // Minimal `(a, b, c)` triples where interval-Paeth comparison boundaries
        // (`a > lo`, `a < hi`, `a > mid`, `mid` rounding, `k_a`, `vlo`/`vhi`) diverge.
        const BOUNDARY_TRIPLES: [(u8, u8, u8); 5] =
            [(0, 3, 2), (3, 0, 1), (0, 2, 1), (0, 3, 1), (3, 0, 2)];

        for (tbpp, bpp) in [(BytesPerPixel::Three, 3usize), (BytesPerPixel::Four, 4)] {
            let mut state = 0x9e37_79b9_7f4a_7c15u64 ^ (bpp as u64);
            let mut next_u8 = || -> u8 {
                state = state.wrapping_mul(6364136223846793005).wrapping_add(1);
                (state >> 56) as u8
            };

            for &width in &[0usize, 1, 2, 3, 4, 5, 6, 7, 8, 9, 16, 33] {
                let row_len = width * bpp;

                // Boundary-triple rows with high residuals (exercising mod-256 wrap in
                // `a_next`, `b_next`, `c_next` feeding the following pixel's `a`).
                for t in 0..BOUNDARY_TRIPLES.len() {
                    let mut prev = vec![0u8; row_len];
                    let mut target = vec![0u8; row_len];
                    for x in 0..width {
                        for ch in 0..bpp {
                            let (a, b, c) = BOUNDARY_TRIPLES[(t + ch) % BOUNDARY_TRIPLES.len()];
                            let (top, bot) = if x % 2 == 0 {
                                (c, a)
                            } else {
                                (b, 250 - ch as u8)
                            };
                            prev[x * bpp + ch] = top;
                            target[x * bpp + ch] = bot;
                        }
                    }
                    if width >= 5 && width % 2 == 1 {
                        for ch in 0..bpp {
                            let (a, b, c) = BOUNDARY_TRIPLES[(t + ch) % BOUNDARY_TRIPLES.len()];
                            prev[(width - 2) * bpp + ch] = c;
                            prev[(width - 1) * bpp + ch] = b;
                            target[(width - 2) * bpp + ch] = a;
                            target[(width - 1) * bpp + ch] = 250 - ch as u8;
                        }
                    }

                    // Filter `target` into residuals, then compare `unfilter` against reference.
                    let mut filtered = vec![0u8; row_len];
                    let mut a = [0u8; 4];
                    let mut c = [0u8; 4];
                    for x in 0..width {
                        for ch in 0..bpp {
                            let idx = x * bpp + ch;
                            let pred = filter_paeth(a[ch], prev[idx], c[ch]);
                            filtered[idx] = target[idx].wrapping_sub(pred);
                            a[ch] = target[idx];
                            c[ch] = prev[idx];
                        }
                    }

                    let mut actual = filtered.clone();
                    let mut expected = filtered;
                    unfilter(tbpp, &prev, &mut actual);
                    unfilter_reference(bpp, &prev, &mut expected);
                    assert_eq!(
                        actual, target,
                        "roundtrip mismatch bpp={bpp} width={width} t={t}"
                    );
                    assert_eq!(
                        actual, expected,
                        "ref mismatch bpp={bpp} width={width} t={t}"
                    );
                }

                // Random rows (small-range and full-range) plus non-multiple-of-bpp remainders
                // and mismatched `previous`/`current` lengths.
                for &extra in &[0usize, 1, bpp - 1] {
                    let prev_len = row_len + extra;
                    let curr_len = row_len + (bpp - 1 - extra);
                    let prev: Vec<u8> = (0..prev_len).map(|_| next_u8()).collect();
                    let orig: Vec<u8> = (0..curr_len).map(|_| next_u8()).collect();
                    let mut actual = orig.clone();
                    let mut expected = orig;
                    unfilter(tbpp, &prev, &mut actual);
                    unfilter_reference(bpp, &prev, &mut expected);
                    assert_eq!(
                        actual, expected,
                        "random/remainder mismatch bpp={bpp} prev_len={prev_len} curr_len={curr_len}"
                    );
                }
            }
        }
    }
}
