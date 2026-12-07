use std::collections::HashSet;
use std::error::Error;
use std::fs;

fn main() -> Result<(), Box<dyn Error>> {
    let input = fs::read_to_string("input.txt")?;

    let buttons: Vec<&str> = input
        .split_whitespace()
        .map(|chunk| chunk.trim_start_matches('[').trim_end_matches(']'))
        .collect();

    // Part 1
    let n = buttons.len();
    let mut numbers: HashSet<i32> = HashSet::new();

    fn go(i: usize, target: usize, cur: i32, numbers: &mut HashSet<i32>, buttons: &[&str]) -> Result<(), Box<dyn Error>> {
        numbers.insert(cur);
        if i > target {
            return Ok(());
        }
        for &button in buttons {
            let mut nxt = cur;
            if button == "oct" {
                nxt = format!("{cur:o}").parse()?;
            } else if button == "bksp" {
                nxt /= 10;
            } else if let Some(factor) = button.strip_prefix('*') {
                nxt *= factor.parse::<i32>()?;
            } else if let Some(divisor) = button.strip_prefix('/') {
                nxt /= divisor.parse::<i32>()?;
            } else if let Some((from, to)) = button.split_once("->") {
                nxt = cur.to_string().replace(from, to).parse()?;
            } else {
                nxt = cur * 10i32.pow(button.len() as u32) + button.parse::<i32>()?;
            }
            go(i + 1, target, nxt, numbers, buttons)?;
        }
        Ok(())
    }

    go(1, 3, 0, &mut numbers, &buttons)?;

    println!("Numbers: {:?}", numbers);

    println!("Part 1: {}", numbers.iter().sum::<i32>());

    Ok(())
}