use anyhow::{Context, Result, ensure};
use aoc2026::Vector2D;
use std::ops::RangeInclusive;

struct SparseGrid {
    // vec of points in the grid - sorted by y (row) and then x (column)
    points: Vec<Vector2D>,
    bounds: Vector2D,
}

fn sort_by_row_then_column(p: &Vector2D) -> (i64, i64) {
    (p.y, p.x)
}

impl SparseGrid {
    fn from_letter_grid<P>(input: &str, predicate: P) -> Result<SparseGrid>
    where
        P: Fn(char) -> bool,
    {
        let widths: Vec<_> = input
            .lines()
            .filter_map(|l| match l.trim() {
                "" => None,
                line => Some(line.len()),
            })
            .collect();

        let height = widths.len();

        ensure!(height > 0, "grid must have at least one row");

        let width = widths[0];
        ensure!(width > 0, "grid must have at least one column");

        // Iterate each line, one character at a time and only include the
        // coordinates of points that predicate returns true for
        let mut points: Vec<Vector2D> = input
            .lines()
            .enumerate()
            .flat_map(|(y, line)| {
                let populated: Vec<_> = line
                    .trim()
                    .chars()
                    .enumerate()
                    .filter_map(|(x, c)| {
                        if predicate(c) {
                            Some(Vector2D {
                                x: x.try_into().unwrap(),
                                y: y.try_into().unwrap(),
                            })
                        } else {
                            None
                        }
                    })
                    .collect();
                populated
            })
            .collect();

        // Sort points by row, then column (so y then x)
        points.sort_by_key(sort_by_row_then_column);

        Ok(SparseGrid {
            points,
            bounds: Vector2D {
                x: width.try_into()?,
                y: height.try_into()?,
            },
        })
    }

    fn row(&self, y: i64) -> Option<&[Vector2D]> {
        // Locate first and last entries that cover this range, do the dumb
        // thing and just walk the array to find the ends for now.
        let range: Option<RangeInclusive<usize>> = self
            .points
            .iter()
            .enumerate()
            // Only take elements up to the point where we have all the ones we
            // need (eg stop early)
            .take_while(|(_, point)| point.y <= y)
            .fold(None, |acc, (i, point)| {
                match &acc {
                    // Not yet found the start as the lower bound is None
                    None => {
                        if point.y == y {
                            // Range of size 1 now we've found a value
                            Some(RangeInclusive::new(i, i))
                        } else {
                            // No updates to make, same state as we entered in
                            acc
                        }
                    }

                    // Found the start already - keep updating end while the y
                    // value is the one we're looking for
                    Some(range) => {
                        if point.y == y {
                            // Extend the range to include this element as well
                            Some(RangeInclusive::new(*range.start(), i))
                        } else {
                            // No updates to make, same state as we entered in
                            acc
                        }
                    }
                }
            });

        range.map(|r| &self.points[r])
    }

    fn points(&self) -> &[Vector2D] {
        &self.points
    }

    fn contains(&self, p: &Vector2D) -> bool {
        self.points
            .binary_search_by_key(&sort_by_row_then_column(p), sort_by_row_then_column)
            .is_ok()
    }

    fn bounds(&self) -> &Vector2D {
        &self.bounds
    }
}

fn sparse_grid_from_tree_map(input: &str) -> Result<SparseGrid> {
    SparseGrid::from_letter_grid(input, |c| c == '#')
}

fn count_grid_aligned_squares(map: &SparseGrid) -> Result<usize> {
    let mut squares = 0;

    // Walk each row one at a time
    for y in 0..map.bounds().y {
        let row = match map.row(y) {
            Some(row) => row,
            None => continue,
        };

        // Check for squares based on the top-left tile
        for i in 0..row.len() {
            let top_left = row[i];

            // Take the rest of the trees in the row as potential top-right corners
            for top_right in row.iter().skip(i + 1) {
                // Number of tiles the side is long (including 0 for tiles like ##)
                let side_len = top_right.x - top_left.x - 1;

                // Where does tthe bottom row need to be for this to be a square
                let bottom_row = top_left.y + side_len + 1;

                let bottom_left = Vector2D {
                    x: top_left.x,
                    y: bottom_row,
                };
                let bottom_right = Vector2D {
                    x: top_right.x,
                    y: bottom_row,
                };

                if map.contains(&bottom_left) && map.contains(&bottom_right) {
                    squares += 1;
                }
            }
        }
    }

    Ok(squares)
}

fn count_squares(map: &SparseGrid) -> Result<usize> {
    let mut squares: Vec<Vec<Vector2D>> = Vec::new();
    // Iterate every 'top left'
    for (i, top_left) in map.points().iter().enumerate() {
        // Use every 'top right' to define a potential square
        for top_right in map.points().iter().skip(i + 1) {
            let edge_vec = *top_right - *top_left;

            let bottom_left = *top_left + edge_vec.rotate_90_clockwise();
            let bottom_right = *top_right + edge_vec.rotate_90_clockwise();

            if map.contains(&bottom_left) && map.contains(&bottom_right) {
                let mut square = vec![*top_left, *top_right, bottom_left, bottom_right];
                // Create a canonical points order for squares
                square.sort_by_key(sort_by_row_then_column);
                squares.push(square);
            }
        }
    }

    // Now sort all the squares to remove duplicates
    squares.sort_by_key(|square| {
        assert!(square.len() == 4);

        [
            sort_by_row_then_column(&square[0]),
            sort_by_row_then_column(&square[1]),
            sort_by_row_then_column(&square[2]),
            sort_by_row_then_column(&square[3]),
        ]
    });

    // And remove duplicates
    squares.dedup();

    Ok(squares.len())
}

fn main() -> Result<()> {
    let input = std::fs::read_to_string("./inputs/day03.txt").context("failed to read input")?;

    let map = sparse_grid_from_tree_map(&input).context("failed to create map")?;

    println!(
        "Trees in grid aligned squares {}",
        count_grid_aligned_squares(&map)?
    );

    println!("Trees in unaligned squares {}", count_squares(&map)?);

    Ok(())
}

#[cfg(test)]
mod day03tests {
    use super::*;
    use googletest::prelude::{eq, expect_that, gtest, ok};

    #[gtest]
    fn part1_example1() {
        let grid = sparse_grid_from_tree_map(concat!(
            "#...#\n", ".....\n", ".....\n", ".....\n", "#...#\n"
        ))
        .expect("test input valid");

        expect_that!(count_grid_aligned_squares(&grid), ok(eq(&1)));
    }

    #[gtest]
    fn part1_example2() {
        let grid = sparse_grid_from_tree_map(concat!(
            ".#..#\n", ".....\n", ".....\n", ".#..#\n", ".....\n",
        ))
        .expect("test input valid");

        expect_that!(count_grid_aligned_squares(&grid), ok(eq(&1)));
    }

    #[gtest]
    fn part1_example3() {
        let grid = sparse_grid_from_tree_map(concat!(
            ".....\n", ".....\n", ".##..\n", ".##..\n", ".....\n",
        ))
        .expect("test input valid");

        expect_that!(count_grid_aligned_squares(&grid), ok(eq(&1)));
    }

    #[gtest]
    fn part1_example4() {
        let grid = sparse_grid_from_tree_map(concat!(
            "#.###\n", ".##.#\n", "##.##\n", ".#.#.\n", ".##.#\n"
        ))
        .expect("test input valid");

        expect_that!(count_grid_aligned_squares(&grid), ok(eq(&1)));
    }

    #[gtest]
    fn part1_example5() {
        let grid = sparse_grid_from_tree_map(concat!("#..#\n", ".##.\n", ".##.\n", "#..#\n"))
            .expect("test input valid");

        expect_that!(count_grid_aligned_squares(&grid), ok(eq(&2)));
    }

    #[gtest]
    fn part1_example6() {
        let grid = sparse_grid_from_tree_map(concat!(
            "#...#\n", ".....\n", "..#.#\n", ".....\n", "#.#.#\n"
        ))
        .expect("test input valid");

        expect_that!(count_grid_aligned_squares(&grid), ok(eq(&2)));
    }

    #[gtest]
    fn part1_example7() {
        let grid = sparse_grid_from_tree_map(concat!(
            "#...#..\n",
            ".......\n",
            "..#...#\n",
            ".......\n",
            "#...#..\n",
            ".......\n",
            "..#...#\n",
        ))
        .expect("test input valid");

        expect_that!(count_grid_aligned_squares(&grid), ok(eq(&2)));
    }

    #[gtest]
    fn part1_example8() {
        let grid = sparse_grid_from_tree_map(concat!(
            ".##..\n", ".##.#\n", ".....\n", "#.##.\n", "..##.\n"
        ))
        .expect("test input valid");

        expect_that!(count_grid_aligned_squares(&grid), ok(eq(&2)));
    }

    #[gtest]
    fn part1_example9() {
        let grid = sparse_grid_from_tree_map(concat!(
            "#.#.#\n", ".....\n", "#.#.#\n", ".....\n", "#.#.#\n"
        ))
        .expect("test input valid");

        expect_that!(count_grid_aligned_squares(&grid), ok(eq(&5)));
    }

    #[gtest]
    fn part1_example10() {
        let grid = sparse_grid_from_tree_map(concat!(
            "#####\n", "#####\n", "#####\n", "#####\n", "#####\n"
        ))
        .expect("test input valid");

        expect_that!(count_grid_aligned_squares(&grid), ok(eq(&30)));
    }

    #[gtest]
    fn part2_example1() {
        let grid = sparse_grid_from_tree_map(concat!(
            "#...#\n", ".....\n", ".....\n", ".....\n", "#...#\n",
        ))
        .expect("test input valid");

        expect_that!(count_squares(&grid), ok(eq(&1)));
    }

    #[gtest]
    fn part2_example2() {
        let grid = sparse_grid_from_tree_map(concat!(
            ".#...\n", "....#\n", ".....\n", "#....\n", "...#.\n",
        ))
        .expect("test input valid");

        expect_that!(count_squares(&grid), ok(eq(&1)));
    }

    #[gtest]
    fn part2_example3() {
        let grid = sparse_grid_from_tree_map(concat!(
            "..#..\n", ".....\n", "#...#\n", ".....\n", "..#..\n",
        ))
        .expect("test input valid");

        expect_that!(count_squares(&grid), ok(eq(&1)));
    }

    #[gtest]
    fn part2_example4() {
        let grid = sparse_grid_from_tree_map(concat!(
            "....#..\n",
            ".......\n",
            "#......\n",
            ".......\n",
            "......#\n",
            ".......\n",
            "..#....\n",
        ))
        .expect("test input valid");

        expect_that!(count_squares(&grid), ok(eq(&1)));
    }

    #[gtest]
    fn part2_example5() {
        let grid = sparse_grid_from_tree_map(concat!(
            "#..#..#\n",
            ".......\n",
            ".......\n",
            "#..#..#\n",
            ".......\n",
            ".......\n",
            "#..#..#\n",
        ))
        .expect("test input valid");

        expect_that!(count_squares(&grid), ok(eq(&6)));
    }
    #[gtest]
    fn part2_example6() {
        let grid = sparse_grid_from_tree_map(concat!(
            "..#....\n",
            "....#..\n",
            ".#....#\n",
            "...#...\n",
            "#....#.\n",
            "..#....\n",
            "....#..\n",
        ))
        .expect("test input valid");

        expect_that!(count_squares(&grid), ok(eq(&6)));
    }
    #[gtest]
    fn part2_example7() {
        let grid = sparse_grid_from_tree_map(concat!(
            "#.###\n", ".##.#\n", "##.##\n", ".#.#.\n", ".##.#\n",
        ))
        .expect("test input valid");

        expect_that!(count_squares(&grid), ok(eq(&5)));
    }
    #[gtest]
    fn part2_example8() {
        let grid = sparse_grid_from_tree_map(concat!(
            "#######\n",
            "#######\n",
            "#######\n",
            "#######\n",
            "#######\n",
            "#######\n",
            "#######\n",
        ))
        .expect("test input valid");

        expect_that!(count_squares(&grid), ok(eq(&196)));
    }
}
