use anyhow::{Context, Result};

#[derive(Debug, Copy, Clone, PartialEq)]
struct ItemCount {
    id: i32,
    count: usize,
}

fn parse_number_list(contents: &str) -> Result<Vec<i32>> {
    contents
        .split('\n')
        .filter_map(|line| {
            if line.is_empty() {
                None
            } else {
                Some(
                    line.parse()
                        .with_context(|| format!("failed to parse '{line}' as i32")),
                )
            }
        })
        .collect()
}

fn topk(k: usize, mut nums: Vec<i32>) -> Vec<ItemCount> {
    nums.sort();

    // Counts each item id  into item_id + count structs
    let mut item_counts: Vec<ItemCount> = nums.into_iter().fold(Vec::new(), |mut acc, item_id| {
        match acc.last_mut() {
            Some(item_count) => {
                if item_count.id == item_id {
                    // Increment count of last item
                    item_count.count += 1;
                } else {
                    // Create a new item with count 1
                    acc.push(ItemCount {
                        id: item_id,
                        count: 1,
                    });
                }
            }

            // Special case - very first element
            None => {
                acc.push(ItemCount {
                    id: item_id,
                    count: 1,
                });
            }
        }

        acc
    });

    item_counts.sort_by_key(|item_count| item_count.count);

    item_counts.into_iter().rev().take(k).collect()
}

fn bottomk(k: usize, mut nums: Vec<i32>) -> Vec<ItemCount> {
    nums.sort();

    // Counts each item id  into item_id + count structs
    let mut item_counts: Vec<ItemCount> = nums.into_iter().fold(Vec::new(), |mut acc, item_id| {
        match acc.last_mut() {
            Some(item_count) => {
                if item_count.id == item_id {
                    // Increment count of last item
                    item_count.count += 1;
                } else {
                    // Create a new item with count 1
                    acc.push(ItemCount {
                        id: item_id,
                        count: 1,
                    });
                }
            }

            // Special case - very first element
            None => {
                acc.push(ItemCount {
                    id: item_id,
                    count: 1,
                });
            }
        }

        acc
    });

    item_counts.sort_by_key(|item_count| item_count.count);

    item_counts.into_iter().take(k).collect()
}

fn main() -> Result<()> {
    let input = std::fs::read_to_string("inputs/day01.txt")?;

    let most_frequent = topk(3, parse_number_list(input.as_ref())?);

    println!("Most frequent 3 items: {:?}", most_frequent);
    let part1_answer: usize = most_frequent.iter().fold(1usize, |acc, item_count| {
        let id: usize = item_count.id.try_into().unwrap();
        acc * id
    });
    println!("   part1 answer: {part1_answer}");

    let least_frequent = bottomk(3, parse_number_list(input.as_ref())?);

    println!("Least frequent 3 items: {:?}", least_frequent);
    let part2_answer: usize = least_frequent.iter().fold(1usize, |acc, item_count| {
        let id: usize = item_count.id.try_into().unwrap();
        acc * id
    });
    println!("   part2 answer: {part2_answer}");

    Ok(())
}

#[cfg(test)]
mod day01tests {
    use super::*;
    use googletest::prelude::{container_eq, expect_that, gtest, pat, unordered_elements_are};

    const EXAMPLE: &str = "
57
57
55
57
76
78
57
45
43
78
43
76
43
78
57
45
57
76
43
43
76";

    #[gtest]
    fn test_parse() {
        let item_list = parse_number_list(EXAMPLE).expect("list to parse");

        expect_that!(
            item_list,
            container_eq([
                57, 57, 55, 57, 76, 78, 57, 45, 43, 78, 43, 76, 43, 78, 57, 45, 57, 76, 43, 43, 76,
            ])
        );
    }

    #[gtest]
    fn part_1_example() {
        let item_list = parse_number_list(EXAMPLE).expect("list to parse");

        let most_common = topk(3, item_list);

        expect_that!(
            most_common,
            unordered_elements_are![
                pat!(&ItemCount { id: 76, .. }),
                pat!(&ItemCount { id: 57, .. }),
                pat!(&ItemCount { id: 43, .. }),
            ]
        )
    }
}
