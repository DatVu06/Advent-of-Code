use std::error::Error;
use std::fs;
use std::collections::HashMap;

fn main() -> Result<(), Box<dyn Error>> {
    let input: String = fs::read_to_string("input.txt")?;
    let charMap: HashMap<char, i32> = HashMap::from([('r', 0), ('o', 1), ('y', 2), ('g', 3), ('b', 4), ('v', 5)]);
    let (mut pos, mut ans1): (i32, i32) = (0, 0);

    // Part 1
    for c in input.chars() {
        if let Some(&val) = charMap.get(&c) {
            if val <= pos {
                ans1 += 6 - pos + val;
            } else {
                ans1 += val - pos;
            }
            pos = val;
        }
    }

    println!("Part 1: {}", ans1);

    // Part 2

    let mut freq: HashMap<char, i32> = HashMap::new();
    let mut ans2: i32 = 0;
    for c in input.chars() {
        if let Some(&val) = charMap.get(&c) {
            *freq.entry(c).or_insert(0) += 1;
        }
    }
    let str = "oygbvr";
    pos = 0;
    for c in str.chars().rev() {
        if let Some(&count) = freq.get(&c) {
            if count > 1 {
                ans2 += 6 * (count - 1);
            }
            let nxt = charMap[&c];
            if nxt <= pos {
                ans2 += 6 - pos + nxt;
            } else {
                ans2 += nxt - pos;
            }
            pos = nxt;
        }
    }
    println!("Part 2: {}", ans2);

    Ok(())
}
