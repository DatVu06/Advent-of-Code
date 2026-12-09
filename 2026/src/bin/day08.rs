use std::error::Error;
use std::fs;

fn parse_input(input: &str) -> Result<(&str, i64, i64), Box<dyn Error>> {
    let mut lines = input.lines();
    let seed = lines.next().unwrap().split_once(": ").unwrap().1.trim();
    let st = lines.next().unwrap().split_once(": ").unwrap().1.trim().parse::<i64>()? - 1i64;
    let length = lines.next().unwrap().split_once(": ").unwrap().1.trim().parse::<i64>()?;
    Ok((seed, st, length))
}

fn solve(seed: &str, pos: i64) -> char {
    let sz = seed.len() as i64;
    if pos < sz {
        return seed.chars().nth(pos as usize).unwrap();
    }

    let mut offset = pos - sz;
    if offset == 0 {
        return seed.chars().nth(0).unwrap();
    }

    let (mut l, mut r) = (1i64, ((pos as f64).sqrt() * 10.0) as i64);
    while l < r {
        let m = (l + r + 1) / 2;
        if m * (m + 1) / 2 <= offset {
            l = m;
        } else {
            r = m - 1;
        }
    }

    offset -= r * (r + 1) / 2;
    solve(seed, 2 * r - offset)
}

fn main() -> Result<(), Box<dyn Error>> {
    let input = fs::read_to_string("input.txt")?;
    let (seed, st, length) = parse_input(&input)?;

    // Part 1
    print!("Part 1: ");
    for i in 0..length {
        print!("{}", solve(seed, st + i));
    }
    println!();

    // Part 2
    let offset = 100000000000000i64;
    print!("Part 2: ");
    for i in 0..length {
        print!("{}", solve(seed, offset + st + i));
    }
    println!();

    Ok(())
}