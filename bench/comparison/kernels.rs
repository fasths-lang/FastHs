use std::fs::File;
use std::io::{self, BufRead, BufReader};

fn fib(n: i64) -> i64 {
    if n <= 1 {
        n
    } else {
        fib(n - 1) + fib(n - 2)
    }
}

fn collatz(mut x: i64) -> i64 {
    let mut k = 0;
    while x > 1 {
        x = if x % 2 == 0 { x / 2 } else { 3 * x + 1 };
        k += 1;
    }
    k
}

fn lines(path: &str) -> i64 {
    let mut input = BufReader::new(File::open(path).unwrap());
    let mut s = String::new();
    let mut total = 0;
    loop {
        s.clear();
        if input.read_line(&mut s).unwrap() == 0 {
            break;
        }
        if s.ends_with('\n') {
            s.pop();
        }
        total += s.len() as i64 + *s.as_bytes().last().unwrap() as i64;
    }
    total
}

fn main() {
    let mut args = std::env::args().skip(1);
    let key = args.next().unwrap();
    if key == "lines" {
        println!("{}", lines(&args.next().unwrap()));
        return;
    }
    let mut s = String::new();
    io::stdin().read_line(&mut s).unwrap();
    let n: i64 = s.trim().parse().unwrap();
    let result: i64 = match key.as_str() {
        "fib" => fib(n),
        "loop" => (1..=n).rev().map(|i| (i % 7) * i).sum(),
        "adt" => (1..=n).rev().map(collatz).max().unwrap_or(0),
        "lists" => (0..40)
            .map(|k| {
                (1..=n - k)
                    .rev()
                    .map(|i| i * 3)
                    .filter(|x| x % 2 == 0)
                    .sum::<i64>()
            })
            .sum(),
        _ => unreachable!(),
    };
    println!("{result}");
}
