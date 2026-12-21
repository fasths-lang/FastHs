use autodiff::{diff, F1};
use std::hint::black_box;
use std::io::{self, Read};
use std::time::Instant;

#[inline(always)]
fn derive<const DENSE: bool, const FAST: bool>(i: usize) -> f64 {
    let x = 0.25
        + if DENSE {
            (i as i32) as f64 / 8388608.
        } else {
            (i & 1023) as f64 / 2048.
        };
    if FAST {
        let a = F1 { x, dx: 1. };
        let b: F1 = 1. + a * a;
        let r = 1. / b.x;
        (a.dx - (a.x * r) * b.dx) * r
    } else {
        diff(|v| v / (1. + v * v), x)
    }
}

#[inline(never)]
fn batch<const DENSE: bool, const FAST: bool, const W: usize>(n: usize) -> f64 {
    let mut sums = [0.; W];
    let mut i = 0;
    while i + W <= n {
        for (j, s) in sums.iter_mut().enumerate() {
            *s += derive::<DENSE, FAST>(i + j);
        }
        i += W;
    }
    let mut total: f64 = sums.iter().sum();
    while i < n {
        total += derive::<DENSE, FAST>(i);
        i += 1;
    }
    total
}

fn ad<const DENSE: bool>(n: usize, method: usize) -> f64 {
    match method {
        0 => batch::<DENSE, false, 1>(n),
        1 => batch::<DENSE, false, 8>(n),
        2 => batch::<DENSE, true, 8>(n),
        3 => batch::<DENSE, false, 4>(n),
        4 => {
            let mut sum = 0.;
            let mut i = 0;
            while i + 1 < n {
                sum += derive::<DENSE, false>(i);
                sum += derive::<DENSE, false>(i + 1);
                i += 2;
            }
            if i < n {
                sum += derive::<DENSE, false>(i);
            }
            sum
        }
        _ => panic!(),
    }
}

fn input(len: usize, seed: usize, pre: bool) -> Vec<u8> {
    let mut a: Vec<_> = (0..len).map(|i| (i * 37 + (i >> 4) + seed) as u8).collect();
    if pre {
        for p in a.chunks_exact_mut(4) {
            for j in 0..3 {
                p[j] = ((p[j] as u16 * p[3] as u16 + 127) / 255) as u8;
            }
        }
    }
    a
}

#[inline(never)]
fn pixels(a: &[u8], b: &[u8], out: &mut [u8], over: bool) {
    for ((src, dst), o) in a
        .chunks_exact(4)
        .zip(b.chunks_exact(4))
        .zip(out.chunks_exact_mut(4))
    {
        let alpha = src[3] as u16;
        if over {
            for i in 0..4 {
                o[i] = src[i].saturating_add(((dst[i] as u16 * (255 - alpha) + 127) / 255) as u8);
            }
        } else {
            for i in 0..3 {
                o[i] = ((src[i] as u16 * alpha + 127) / 255) as u8;
            }
            o[3] = src[3];
        }
    }
}

#[inline(never)]
fn audio(a: &[u8], b: &[u8], out: &mut [u8]) {
    for ((x, y), o) in a
        .chunks_exact(2)
        .zip(b.chunks_exact(2))
        .zip(out.chunks_exact_mut(2))
    {
        let s = i16::from_le_bytes([x[0], x[1]]);
        let t = i16::from_le_bytes([y[0], y[1]]);
        o.copy_from_slice(&s.saturating_add(t).to_le_bytes());
    }
}

#[inline(never)]
fn xyz(a: &[f64], out: &mut [f64], m: &[f64; 12], n: usize) {
    assert_eq!(a.len(), n * 3);
    assert_eq!(out.len(), n * 3);
    for i in 0..n {
        let (x, y, z) = (a[i], a[i + n], a[i + 2 * n]);
        for j in 0..3 {
            out[j * n + i] = (x * m[4 * j] + y * m[4 * j + 1]) + z * m[4 * j + 2] + m[4 * j + 3];
        }
    }
}

fn checksum(bytes: impl Iterator<Item = u8>) -> u64 {
    bytes
        .enumerate()
        .map(|(i, x)| (1 + (i & 255) as u64) * x as u64)
        .sum()
}

fn main() {
    let mut line = String::new();
    io::stdin().read_to_string(&mut line).unwrap();
    let v: Vec<usize> = line
        .split_whitespace()
        .map(|s| s.parse().unwrap())
        .collect();
    let (task, n, method) = (v[0], v[1], v[2]);
    assert!(task <= 5 && n > 0 && n <= 8388608);
    if task < 2 {
        for _ in 0..2 {
            let start = Instant::now();
            let count = black_box(n);
            let s = black_box(if task == 0 {
                ad::<false>(count, method)
            } else {
                ad::<true>(count, method)
            });
            println!("{}\n{s:.17}", start.elapsed().as_nanos());
        }
    } else if task == 5 {
        let mut a = vec![0.; n * 3];
        for i in 0..n {
            a[i] = (7 * i & 255) as f64;
            a[i + n] = (3 * i & 511) as f64;
            a[i + 2 * n] = (11 * i & 127) as f64;
        }
        let m = black_box([
            0.75, 0.25, 0.5, 2., -0.5, 1., 0.125, 4., 0.25, 0.125, 1.25, -1.,
        ]);
        let mut out = vec![0.; n * 3];
        for _ in 0..2 {
            let start = Instant::now();
            xyz(&a, &mut out, &m, n);
            black_box(&out);
            println!(
                "{}\n{}",
                start.elapsed().as_nanos(),
                checksum(out.iter().flat_map(|x| x.to_le_bytes()))
            );
        }
    } else {
        let len = if task == 4 { 2 * n } else { 4 * n };
        let a = input(len, 29, task == 3);
        let b = input(len, 171, task == 3);
        let mut out = vec![0; len];
        for _ in 0..2 {
            let start = Instant::now();
            if task == 4 {
                audio(&a, &b, &mut out)
            } else {
                pixels(&a, &b, &mut out, task == 3)
            }
            black_box(&out);
            println!(
                "{}\n{}",
                start.elapsed().as_nanos(),
                checksum(out.iter().copied())
            );
        }
    }
}
