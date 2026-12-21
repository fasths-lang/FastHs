use std::{env, hint::black_box, time::Instant};

unsafe extern "C" {
    fn erfc(x: f64) -> f64;
}

fn main() {
    let args: Vec<usize> = env::args().skip(1).map(|s| s.parse().unwrap()).collect();
    let n = args[0];
    let x: Vec<f64> = (0..n).map(|i| ((i*7919+73)%65521) as f64/8192.0-4.0).collect();
    let y: Vec<f64> = (0..n).map(|i| 0.375*x[i]+((i*24593+53)%131071) as f64/16384.0-4.0).collect();
    for task in 0..7 {
        for _ in 0..args[1] {
            let mut output = Vec::new();
            let mut hist = [0usize; 64];
            let x = black_box(&x);
            let y = black_box(&y);
            let start = Instant::now();
            let mut value = match task {
                0 => {
                    let a = x.iter().sum::<f64>()/n as f64;
                    a+x.iter().map(|v| (v-a)*(v-a)).sum::<f64>()/(n-1) as f64
                }
                1 | 2 => {
                    let a = x.iter().sum::<f64>()/n as f64;
                    let b = y.iter().sum::<f64>()/n as f64;
                    let (mut xx, mut yy, mut xy) = (0., 0., 0.);
                    for (&u, &v) in x.iter().zip(y) {
                        xx += (u-a)*(u-a);
                        yy += (v-b)*(v-b);
                        xy += (u-a)*(v-b);
                    }
                    if task == 1 { xy/(xx*yy).sqrt() } else { b+(1.-a)*(xy/xx) }
                }
                3 | 4 => {
                    output = if task == 3 {
                        x.iter().map(|v| (-0.5*v*v).exp()*0.3989422804014327).collect()
                    } else {
                        x.iter().map(|v| 0.5*unsafe { erfc(-v*std::f64::consts::FRAC_1_SQRT_2) }).collect()
                    };
                    black_box(&output);
                    0.
                }
                5 => {
                    for &v in x {
                        assert!((-4.0..=4.0).contains(&v));
                        let j = ((v+4.)*8.).ceil() as usize;
                        hist[j.saturating_sub(1)] += 1;
                    }
                    black_box(&hist);
                    0.
                }
                _ => {
                    output = x.clone();
                    let (left, mid, _) = output.select_nth_unstable_by(n/2, |a,b| a.partial_cmp(b).unwrap());
                    if n%2 == 1 { *mid } else { (*mid+left.iter().copied().reduce(f64::max).unwrap())/2. }
                }
            };
            let elapsed = start.elapsed().as_nanos();
            if task == 3 || task == 4 { value = output.iter().sum(); }
            if task == 5 { value = hist.iter().enumerate().map(|(i, v)| (i+1)*v).sum::<usize>() as f64; }
            println!("{task} {elapsed} {value}");
        }
    }
}
