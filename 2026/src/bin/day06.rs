use std::error::Error;
use std::fs;

fn main() -> Result<(), Box<dyn Error>> {
    let input = fs::read_to_string("input.txt")?;
    let N = 10001;

    let mut graph: Vec<Vec<usize>> = vec![Vec::new(); N];
    let mut deg: Vec<usize> = vec![0; N];
    let mut distinctCount = 0;
    let mut visited: Vec<bool> = vec![false; N];

    for line in input.lines().filter(|line| !line.trim().is_empty()) {
        let (light, neighbors) = line
            .split_once('-')
            .ok_or("missing dash")?;

        let light: usize = light.trim().parse()?;
        if visited[light] == false {
            visited[light] = true;
            distinctCount += 1;
        }

        for neighbor in neighbors.split(',') {
            let neighbor: usize = neighbor.trim().parse()?;

            graph[light].push(neighbor);
            graph[neighbor].push(light);
            deg[light] += 1;
            deg[neighbor] += 1;
            if visited[neighbor] == false {
                visited[neighbor] = true;
                distinctCount += 1;
            }
        }
    }

    // Part 1
    let n = (distinctCount as f32).sqrt() as usize;
    let mut grid: Vec<Vec<usize>> = vec![vec![0; n]; n];
    visited = vec![false; N];
    let mut cur: usize = 0;

    for i in 1..N {
        if deg[i] == 2 {
            cur = i;
            break;
        }
    }

    grid[0][0] = cur;
    visited[cur] = true;
    let (mut curX, mut curY) = (0usize, 0usize);
    for t in 0..4 {
        let (x, y) = match t {
            0 => (0, 1),
            1 => (1, 0),
            2 => (0, -1),
            _ => (-1, 0),
        };
        for i in 0..(if t == 3 { n - 2 } else { n - 1 }) {
            curX = curX.checked_add_signed(x).ok_or("row out of bounds")?;
            curY = curY.checked_add_signed(y).ok_or("column out of bounds")?;
            for &neighbor in &graph[cur] {
                if !visited[neighbor] && deg[neighbor] == (if i == n - 2 { 2 } else { 3 }) {
                    cur = neighbor;
                    visited[cur] = true;
                    grid[curX][curY] = cur;
                    break;
                }
            }
        }
    }

    for i in 1..(n - 1) {
        for j in 1..(n - 1) {
            for &neighbor1 in &graph[grid[i - 1][j]] {
                for &neighbor2 in &graph[grid[i][j - 1]] {
                    if neighbor1 == neighbor2 && !visited[neighbor1] {
                        grid[i][j] = neighbor1;
                        visited[neighbor1] = true;
                        break;
                    }
                }
            }
        }
    }

    println!("Part 1 grid:");
    for row in &grid {
        for &val in row {
            print!("{} ", val);
        }
        println!();
    }

    println!("Part 1: {}", grid[n / 2][n / 2]);

    // Part 2
    let coordsSample: Vec<(i32, i32)> = vec![(0, 0), (11, 20), (10, 22), (12, 20)];
    let coordsFinal: Vec<(i32, i32)> = vec![(0, 0), (47, 30), (29, 59), (56, 35)];
    let (mut diffX, mut diffY) = (0.0, 0.0);
    let mut coords: Vec<(f32, f32)> = vec![(0.0, 0.0); N];
    for i in 0..n {
        for j in 0..n {
            coords[grid[i][j]] = (j as f32, i as f32);
        }
    }

    let mut update = |a: usize, b: usize, isFinal: bool| {
        let (x1, y1) = if isFinal { coordsFinal[a] } else { coordsSample[a] };
        let (x2, y2) = if isFinal { coordsFinal[b] } else { coordsSample[b] };
        if coords[b].0 != coords[a].0 {
            diffX = (x2 - x1) as f32 / (coords[b].0 - coords[a].0);
        }
        if coords[b].1 != coords[a].1 {
            diffY = (y2 - y1) as f32 / (coords[b].1 - coords[a].1);
        }
    };

    let isFinal = true;

    if coords[1].0 == coords[2].0 && coords[2].0 == coords[3].0 {
        return Err("cannot calculate x scale: all x differences are zero".into());
    }
    if coords[1].1 == coords[2].1 && coords[2].1 == coords[3].1 {
        return Err("cannot calculate y scale: all y differences are zero".into());
    }
    update(1, 2, isFinal);
    update(2, 3, isFinal);
    update(3, 1, isFinal);

    let finalId: usize = if isFinal { 2026 } else { 7 };
    let finalX = if isFinal { coordsFinal[1].0 } else { coordsSample[1].0 } as f32 + diffX * (coords[finalId].0 - coords[1].0);
    let finalY = if isFinal { coordsFinal[1].1 } else { coordsSample[1].1 } as f32 + diffY * (coords[finalId].1 - coords[1].1);

    println!("Part 2: ({},{})", finalX, finalY);

    Ok(())
}