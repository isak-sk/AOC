use std::cmp::Reverse;
use std::fs;
const FILE_PATH: &str = "../inputs/d1.txt";

fn main() {
    let contents = fs::read_to_string(FILE_PATH).expect("error");
    let mut numbers: Vec<i32> = contents
        .lines()
        .filter_map(|s| s.trim().parse().ok())
        .collect();
    numbers.sort();

    let mut groups: Vec<Vec<i32>> = numbers
        .chunk_by(|a, b| a == b)
        .map(|group| group.to_vec())
        .collect();

    let mut by_len_desc = groups.clone();
    by_len_desc.sort_by_key(|group| Reverse(group.len()));
    let p1: i32 = by_len_desc.iter().take(3).map(|g| g[0]).product();

    let mut by_len_asc = groups;
    by_len_asc.sort_by_key(|group| group.len());
    let p2: i32 = by_len_asc.iter().take(3).map(|g| g[0]).product();

    println!("part 1: {}", p1);
    println!("part 2: {}", p2);
}
