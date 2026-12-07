use std::cmp::min;
use std::error::Error;
use std::fs;

fn main() -> Result<(), Box<dyn Error>> {
    let grid: Vec<Vec<char>> = fs::read_to_string("input.txt")?
        .lines()
        .map(|line| line.chars().collect())
        .collect();

    // Part 1
    let mut ans1 = 0;
    let (n, m) = (grid.len(), grid[0].len());

    for i in 0..n {
        for j in 0..m {
            if grid[i][j] != '#' {
                continue;
            }
            for k in 1..min(n - i, m - j) {
                if grid[i + k][j + k] == '#' && grid[i + k][j] == '#' && grid[i][j + k] == '#' {
                    ans1 += 1;
                }
            }
        }
    }

    println!("Part 1: {}", ans1);

    // Part 2
    let mut ans2 = 0;

    let get = |x: isize, y: isize| -> Option<char> {
        if x >= 0 && x < n as isize && y >= 0 && y < m as isize {
            Some(grid[x as usize][y as usize])
        } else {
            None
        }
    };

    for i in 0..n {
        for j in 0..m {
            if grid[i][j] != '#' {
                continue;
            }
            for a in i..n {
                for b in (if a == i { j + 1 } else { 0 })..m {
                    if grid[a][b] != '#' {
                        continue;
                    }
                    let (dx, dy) = (a as isize - i as isize, b as isize - j as isize);
                    if get(i as isize + dy, j as isize - dx) == Some('#')
                        && get(a as isize + dy, b as isize - dx) == Some('#')
                    {
                        ans2 += 1;
                    }
                }
            }
        }
    }

    println!("Part 2: {}", ans2 / 2);

    Ok(())
}