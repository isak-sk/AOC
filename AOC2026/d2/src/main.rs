use std::fs;

const COLORS: &str = "roygbv";

fn index_of(c: char) -> i64 {
    COLORS.chars().position(|x| x == c).unwrap_or(0) as i64
}

fn key_of(c: char) -> i64 {
    match index_of(c) {
        0 => 6,
        i => i,
    }
}

fn walk(chars: &[char]) -> i64 {
    let mut curr = 0;
    let mut total = 0;
    for &x in chars {
        let dest = index_of(x);
        let step = (dest - curr).rem_euclid(6);
        total += if step != 0 { step } else { 6 };
        curr = dest;
    }
    total
}

fn max_dist(chars: &[char]) -> i64 {
    let mut sorted = chars.to_vec();
    sorted.sort_by_key(|&c| std::cmp::Reverse(key_of(c)));
    walk(&sorted)
}

fn main() -> std::io::Result<()> {
    let content = fs::read_to_string("../inputs/d2.txt")?;
    let chars: Vec<char> = content.chars().filter(|&c| c != '\n').collect();

    println!("part 1: {}", walk(&chars));
    println!("part 2: {}", max_dist(&chars));
    Ok(())
}
