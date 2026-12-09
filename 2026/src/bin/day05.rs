use std::collections::{HashSet, VecDeque};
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

    fn parseButton(button: &str, cur: i32) -> Result<i32, Box<dyn Error>> {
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
        Ok(nxt)
    }

    fn go(i: usize, target: usize, cur: i32, numbers: &mut HashSet<i32>, buttons: &[&str]) -> Result<(), Box<dyn Error>> {
        numbers.insert(cur);
        if i > target {
            return Ok(());
        }
        for &button in buttons {
            let mut nxt = cur;
            let nxt = parseButton(button, cur)?;
            go(i + 1, target, nxt, numbers, buttons)?;
        }
        Ok(())
    }

    go(1, 3, 0, &mut numbers, &buttons)?;

    println!("Numbers: {:?}", numbers);

    println!("Part 1: {}", numbers.iter().sum::<i32>());

    // Part 2
    let mut visited = [false; 10_000];
    let mut queue = VecDeque::new();
    let mut ans2 = 0;
    queue.push_back(0);
    visited[0] = true;

    while let Some(cur) = queue.pop_front() {
        for &button in &buttons {
            if let Ok(nxt) = parseButton(button, cur) {
                if nxt >= 0 && nxt < 10_000 && !visited[nxt as usize] {
                    visited[nxt as usize] = true;
                    queue.push_back(nxt);
                    ans2 += nxt;
                }
            }
        }
    }
    println!("Part 2: {}", ans2);


    Ok(())
}