use anyhow::{Context, Result};

fn waypoint_to_index(w: char) -> usize {
    match w {
        'r' => 0,
        'o' => 1,
        'y' => 2,
        'g' => 3,
        'b' => 4,
        'v' => 5,
        _ => panic!("unexpected waypoint {w}"),
    }
}

fn distance_travelled(program: &str) -> usize {
    let (_, distance) = program.chars().fold((0, 0), |(prev, total), waypoint| {
        let next_index = waypoint_to_index(waypoint);

        let step = if next_index <= prev {
            6 - (prev - next_index)
        } else {
            next_index - prev
        };

        (next_index, total + step)
    });
    distance
}

fn longest_distance_program(program: &str) -> String {
    let mut chars: Vec<_> = program.chars().collect();

    // Longest order always starts with r (to match start waypoint) and then is
    // all of the same character (each given 6 steps) and then the character
    // previous to it (for 5 steps).
    chars.sort_by_key(|w| match w {
        'r' => 0,
        'v' => 1,
        'b' => 2,
        'g' => 3,
        'y' => 4,
        'o' => 5,
        _ => panic!("unexpected waypoint {w}"),
    });
    chars.iter().collect()
}

fn main() -> Result<()> {
    let input =
        std::fs::read_to_string("./inputs/day02.txt").context("failed to load puzzle input")?;
    let trimmed = input.trim();

    let travelled = distance_travelled(trimmed);
    println!("Distance travelled for program {travelled}");

    let longest = longest_distance_program(trimmed);
    let longest_travelled = distance_travelled(&longest);
    println!("Distance travelled for longest program {longest_travelled}");

    Ok(())
}

#[cfg(test)]
mod day02tests {
    use super::*;
    use googletest::prelude::{eq, expect_that, gtest};

    #[gtest]
    fn part1_example1() {
        expect_that!(distance_travelled("roygbv"), eq(11usize));
    }

    #[gtest]
    fn part1_example2() {
        expect_that!(distance_travelled("vbgyor"), eq(30usize));
    }

    #[gtest]
    fn part1_example3() {
        expect_that!(distance_travelled("vvvvvv"), eq(35usize));
    }

    #[gtest]
    fn part2_example1() {
        expect_that!(longest_distance_program("vrvbvg"), eq("rvvvbg"));
    }

    #[gtest]
    fn part2_example2() {
        let longest = longest_distance_program("groovyyoyo");
        expect_that!(distance_travelled(&longest), eq(55usize));
    }

    #[gtest]
    fn part3_example3() {
        let longest = longest_distance_program("roygbvroygbvroygbv");
        expect_that!(distance_travelled(&longest), eq(103usize));
    }
}
