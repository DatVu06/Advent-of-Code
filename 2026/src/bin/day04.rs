use std::error::Error;
use std::fs;

fn main() -> Result<(), Box<dyn Error>> {
    let input = fs::read_to_string("input.txt")?;

    let solve = |barcode: &str| -> usize {
        let colors = barcode.trim().as_bytes();
        let n = colors.len();
        for i in 1..=n {
            let mut cur = colors.to_vec();
            let mut ok = true;
            for j in 0..n {
                if cur[j % i] == b'?' {
                    cur[j % i] = cur[j];
                }
                if cur[j] != b'?' && cur[j % i] != cur[j] {
                    ok = false;
                    break;
                }
            }
            if ok {
                return i;
            }
        }
        n
    };

    // Part 1
    let mut ans1 = 0;
    for barcode in input.lines() {
        ans1 += solve(barcode);
    }

    println!("Part 1: {}", ans1);

    // Part2
    let ans2 = solve(&(input.lines().collect::<String>()));
    println!("Part 2: {}", ans2);

    Ok(())
}