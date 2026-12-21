use std::io::{self, Read};
use std::time::Instant;

#[inline(always)]
fn derivative(i: usize) -> f64 {
    let x = 0.25 + (i % 1024) as f64 / 2048.;
    autodiff::diff(|v| v / (1. + v * v), x)
}

fn one(task: usize, n: usize, method: &str) {
    match (task, method) {
        (0, "autodiff" | "autodiff-pair") => {
            let mut s = 0.;
            let mut i = 0;
            let start = Instant::now();
            if method == "autodiff-pair" {
                while i + 1 < n {
                    s += derivative(i);
                    s += derivative(i + 1);
                    i += 2;
                }
            }
            while i < n {
                s += derivative(i);
                i += 1;
            }
            let elapsed = start.elapsed().as_nanos();
            println!("{elapsed}\n{s:.17}");
        }
        (3, "matrixmultiply") if n <= 2000 => {
            let mut a = vec![0.; n * n];
            let mut b = vec![0.; n * n];
            for i in 0..n {
                for j in 0..n {
                    a[i * n + j] = (((31 * i + 7 * j + i * j) % 257) as f64 - 128.) / 128.;
                    b[i * n + j] = (((13 * i + 19 * j + i * j) % 251) as f64 - 125.) / 128.;
                }
            }
            let stride = n as isize;
            let start = Instant::now();
            let mut c = Vec::<f64>::with_capacity(n * n);
            // Three non-overlapping contiguous matrices, beta zero.
            // dgemm writes each of the n*n output entries before set_len.
            unsafe {
                matrixmultiply::dgemm(
                    n,
                    n,
                    n,
                    1.,
                    a.as_ptr(),
                    stride,
                    1,
                    b.as_ptr(),
                    stride,
                    1,
                    0.,
                    c.as_mut_ptr(),
                    stride,
                    1,
                );
                c.set_len(n * n);
            }
            let elapsed = start.elapsed().as_nanos();
            let s: f64 = c.iter().map(|x| x * x).sum();
            println!("{elapsed}\n{s:.17}");
        }
        _ => panic!("unsupported benchmark"),
    }
}

fn main() {
    let method = std::env::args().nth(1).unwrap();
    let mut line = String::new();
    io::stdin().read_to_string(&mut line).unwrap();
    let mut numbers = line.split_whitespace().map(|s| s.parse::<usize>().unwrap());
    let task = numbers.next().unwrap();
    let n = numbers.next().unwrap();
    assert!(n > 0 && n <= i32::MAX as usize);
    one(task, n, &method);
    one(task, n, &method);
}
