use std::{collections::HashSet, fs};
const FILE_PATH: &str = "exd3.txt";

fn get_coords(rows: Vec<&str>) -> Vec<(i32, i32)> {
    let mut coords: Vec<(i32, i32)> = Vec::new();
    for (y, row) in rows.iter().enumerate() {
        for (x, c) in row.chars().enumerate() {
            if c == '#' {
                coords.push((x as i32, y as i32));
            }
        }
    }
    coords
}

fn is_square(coords: Vec<(i32, i32)>) -> bool {
    let xs: HashSet<i32> = coords.iter().map(|(x, _)| *x).collect();
    let ys: HashSet<i32> = coords.iter().map(|(_, y)| *y).collect();

    if xs.len() != 2 || ys.len() != 2 {
        return false;
    }

    let width = xs.iter().max().unwrap() - xs.iter().min().unwrap();
    let height = ys.iter().max().unwrap() - ys.iter().min().unwrap();

    if width != height {
        return false;
    }

    let points: HashSet<(i32, i32)> = coords.into_iter().collect();

    xs.iter()
        .all(|x| ys.iter().all(|y| points.contains(&(*x, *y))))
}

fn main() {
    let content = fs::read_to_string(FILE_PATH).expect("error");
    let lines: Vec<&str> = content.lines().collect();
    println!("{:?}", lines);
    let coords: Vec<(i32, i32)> = get_coords(lines);

    println!("{:?}", coords);
}
