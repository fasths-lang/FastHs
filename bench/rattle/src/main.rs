// The same source is compiled by Rattle's Rust dialect and rustc.
fn x_at(i: usize) -> usize { (7919 * i + 73) % 65521 }
fn y_at(i: usize) -> usize { (24593 * i + 53) % 131071 }

fn collatz(n: usize) -> usize {
    let mut best = 0;
    let mut i = n;
    while i != 0 {
        let mut x = i;
        let mut k = 0;
        while x != 1 {
            x = if x % 2 == 0 { x / 2 } else { 3 * x + 1 };
            k += 1;
        }
        best = best.max(k);
        i -= 1;
    }
    best
}

fn euclid(n: usize) -> usize {
    let mut sum = 0;
    for i in 0..n {
        let mut a = x_at(i) + 1;
        let mut b = y_at(i) + 1;
        while b != 0 {
            let r = a % b;
            a = b;
            b = r;
        }
        sum += a;
    }
    sum
}

fn sieve(n: usize) -> usize {
    let mut a = vec![0usize; n + 1];
    let mut count = 0;
    for i in 2..n+1 {
        if a[i] == 0 {
            count += 1;
            let mut j = i*i;
            while j <= n {
                a[j] = 1;
                j += i;
            }
        }
    }
    count
}

fn dot(n: usize) -> usize {
    let a: Vec<usize> = (0..n).map(|i| x_at(i)).collect();
    let b: Vec<usize> = (0..n).map(|i| y_at(i)).collect();
    let mut sum = 0;
    for i in 0..n { sum += a[i] * b[i]; }
    sum
}

fn checksum(a: &[usize]) -> usize {
    let mut sum = 0;
    for i in 0..a.len() { sum += (i+1) * a[i]; }
    sum
}

fn hist(n: usize) -> usize {
    let mut bins = vec![0usize; 256];
    for i in 0..n { bins[x_at(i) & 255] += 1; }
    checksum(&bins)
}

fn edit(n: usize) -> usize {
    let a: Vec<usize> = (0..n).map(|i| x_at(i) & 15).collect();
    let b: Vec<usize> = (0..n).map(|i| y_at(i) & 15).collect();
    let mut row: Vec<usize> = (0..n+1).collect();
    for i in 1..n+1 {
        let x = a[i-1];
        let mut diag = i-1;
        let mut left = i;
        row[0] = i;
        for j in 1..n+1 {
            let top = row[j];
            let cost = if x == b[j-1] { 0 } else { 1 };
            let cell = (diag+cost).min(1+left.min(top));
            row[j] = cell;
            diag = top;
            left = cell;
        }
    }
    row[n]
}

fn matrix(n: usize) -> usize {
    let a: Vec<f64> = (0..n*n).map(|i| (x_at(i) & 31) as f64).collect();
    let b: Vec<f64> = (0..n*n).map(|i| (y_at(i) & 31) as f64).collect();
    let mut c = vec![0.0; n*n];
    for i in 0..n {
        for k in 0..n {
            let x = a[i*n+k];
            for j in 0..n {
                c[i*n+j] += x * b[k*n+j];
            }
        }
    }
    let mut sum = 0.0;
    for i in 0..n*n { sum += c[i]; }
    sum as usize
}

fn sorted(n: usize) -> usize {
    let mut a: Vec<usize> = (0..n).map(|i| x_at(i)).collect();
    a.sort_unstable();
    checksum(&a)
}

fn integral(n: usize) -> usize {
    let step = 1.0 / (n as f64);
    let mut sum = 0.0;
    for i in 0..n {
        let x = (i as f64 + 0.5) * step;
        sum += 4.0 / (1.0 + x*x);
    }
    (1.0e9 * (sum * step)) as usize
}

fn pipeline(n: usize) -> usize {
    (0..n).map(|i| x_at(i)).filter(|x| *x & 3 != 0).map(|x| x*x+3).sum()
}

fn search(n: usize) -> usize {
    let a: Vec<usize> = (0..n).map(|i| 3*i+1).collect();
    let mut sum = 0;
    for i in 0..n {
        let x = (i*7919+73) % (3*n);
        let mut lo = 0;
        let mut hi = n;
        while lo < hi {
            let mid = lo+(hi-lo)/2;
            if a[mid] < x { lo = mid+1; } else { hi = mid; }
        }
        sum += lo;
    }
    sum
}

fn main() {
    let args: Vec<String> = std::env::args().collect();
    let job: usize = args[1].parse().unwrap();
    let n: usize = args[2].parse().unwrap();
    assert!(n > 0 && n <= 32000000 && (job != 6 || n <= 1024));
    let answer = match job {
        0 => collatz(n),
        1 => euclid(n),
        2 => sieve(n),
        3 => dot(n),
        4 => hist(n),
        5 => edit(n),
        6 => matrix(n),
        7 => sorted(n),
        8 => integral(n),
        9 => pipeline(n),
        10 => search(n),
        _ => panic!("invalid workload"),
    };
    println!("{}", answer);
}
