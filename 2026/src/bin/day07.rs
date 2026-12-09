use std::collections::{HashMap, HashSet, VecDeque};
use std::error::Error;
use std::fs;

const EPS: f64 = 1e-9;

struct Equation {
    terms: Vec<(usize, f64)>,
    rhs: (f64, f64),
}

fn parse_pair(s: &str) -> Result<(f64, f64), Box<dyn Error>> {
    let (x, y) = s.trim().split_once(',').ok_or("expected 'x,y'")?;
    Ok((x.trim().parse()?, y.trim().parse()?))
}

// Gauss Jordan solver
fn solve(n: usize, equations: &[Equation]) -> Result<Vec<Option<(f64, f64)>>, Box<dyn Error>> {
    let mut m = vec![vec![0.0; n + 2]; equations.len()];
    for (row, eq) in m.iter_mut().zip(equations) {
        for &(col, coef) in &eq.terms {
            row[col] += coef;
        }
        row[n] = eq.rhs.0;
        row[n + 1] = eq.rhs.1;
    }

    let mut pivot_cols = Vec::new();
    let mut r = 0;
    for col in 0..n {
        if r == m.len() {
            break;
        }
        let best = (r..m.len()).max_by(|&i, &j| m[i][col].abs().total_cmp(&m[j][col].abs())).unwrap();
        if m[best][col].abs() < EPS {
            continue;
        }
        m.swap(r, best);
        let p = m[r][col];
        m[r].iter_mut().for_each(|v| *v /= p);
        let pivot_row = m[r].clone();
        for (i, row) in m.iter_mut().enumerate() {
            let f = row[col];
            if i != r && f.abs() > EPS {
                row.iter_mut().zip(&pivot_row).for_each(|(v, p)| *v -= f * p);
            }
        }
        pivot_cols.push(col);
        r += 1;
    }

    if let Some(row) = m[r..].iter().find(|row| row[n].abs() > 1e-6 || row[n + 1].abs() > 1e-6) {
        return Err(format!("inconsistent equations (residual {}, {})", row[n], row[n + 1]).into());
    }

    let mut is_pivot = vec![false; n];
    pivot_cols.iter().for_each(|&c| is_pivot[c] = true);

    let mut result = vec![None; n];
    for (row, &col) in pivot_cols.iter().enumerate() {
        let depends_on_free = (0..n).any(|c| !is_pivot[c] && m[row][c].abs() > EPS);
        if !depends_on_free {
            result[col] = Some((m[row][n], m[row][n + 1]));
        }
    }
    Ok(result)
}

fn main() -> Result<(), Box<dyn Error>> {
    let input = fs::read_to_string("input.txt")?;
    
    let mut ids: HashMap<String, usize> = HashMap::new();
    let mut equations = Vec::new();
    let mut id = |name: &str| -> usize {
        let next = ids.len();
        *ids.entry(name.to_owned()).or_insert(next)
    };

    for line in input.lines().filter(|l| !l.trim().is_empty()) {
        let (loc, rel) = line.split_once(" is ").ok_or("missing ' is '")?;
        let l = id(loc.trim());
        let rel = rel.trim();
        let equation = if let Some(pos) = rel.strip_prefix("at ") {
            Equation { terms: vec![(l, 1.0)], rhs: parse_pair(pos)? }
        } else if let Some(pair) = rel.strip_prefix("between ") {
            let (a, b) = pair.split_once(" and ").ok_or("expected 'A and B'")?;
            let (a, b) = (id(a.trim()), id(b.trim()));
            Equation { terms: vec![(l, 2.0), (a, -1.0), (b, -1.0)], rhs: (0.0, 0.0) }
        } else {
            let (offset, base) = rel.split_once(" from ").ok_or("expected 'from'")?;
            let b = id(base.trim());
            Equation { terms: vec![(l, 1.0), (b, -1.0)], rhs: parse_pair(offset)? }
        };
        equations.push(equation);
    }

    let solution = solve(ids.len(), &equations)?;

    // Part 1
    println!("Part 1: Location of SHOVEL is {},{}", solution[ids["SHOVEL"]].unwrap().0.round(), solution[ids["SHOVEL"]].unwrap().1.round());
    // Part 2
    println!("Part 2: Location of X is {},{}", solution[ids["X"]].unwrap().0.round(), solution[ids["X"]].unwrap().1.round());

    Ok(())
}