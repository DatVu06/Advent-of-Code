use std::error::Error;
use std::fs;
use std::collections::HashMap;

fn main() -> Result<(), Box<dyn Error>> {
    let input = fs::read_to_string("input.txt")?;

    let numbers: Vec<i64> = input
        .lines()
        .map(str::parse)
        .collect::<Result<_, _>>()?;

    let mut freq = HashMap::new();
    for &num in &numbers {
        *freq.entry(num).or_insert(0) += 1;
    }

    let mut freq_vec: Vec<_> = freq.into_iter().collect();
    freq_vec.sort_by(|a, b| b.1.cmp(&a.1));

    // Part 1
    let mut ans = 1;
    for i in 0..3 {
        ans *= freq_vec[i].0;
    }
    println!("Part 1: {ans}");

    // Part 2
    let mut ans2 = 1;
    let sz = freq_vec.len();
    for i in 0..3 {
        ans2 *= freq_vec[sz - 1 - i].0;
    }
    println!("Part 2: {ans2}");

    Ok(())
}