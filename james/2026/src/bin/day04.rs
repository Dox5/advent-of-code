use anyhow::{Context, Error, Result, anyhow, bail};
use std::fmt::{Display, Error as FmtError};
use std::str::FromStr;

#[derive(PartialEq, Clone, Debug)]
struct IllegibleBarCode {
    bar_code: String,
}

// Check if the given pattern creates target
fn test_instructions(target: &str, pattern: &str) -> bool {
    target
        .chars()
        .zip(pattern.chars().cycle().take(target.len()))
        .fold(true, |matching, (t, p)| {
            if t == '?' {
                // matching status unchanged - pattern can have any value here
                matching
            } else {
                // Keep matching while we were matching and these characters match
                matching && t == p
            }
        })
}

// For the given offset and repeat does this position have a constant value
// that could be used?
// If the position always has the same value then that value is returned (eg if
// it's always an r at every step)
// This function allows ? to appear in that pattern it will only return None if
// a conflict is found (eg that position has an r and the next step is b).
// If every position is ? then ? is returned
fn constant_over_bar_code(bar_code: &str, offset: usize, step: usize) -> Option<char> {
    // Walk all characters at the position and figure out if it's constant. We
    // always start with a ? as that is the identity value and distinguishes
    // 'conflict' and 'first iteration'
    bar_code
        .chars()
        .skip(offset)
        .step_by(step)
        .fold(Some('?'), |acc, c| {
            match acc {
                Some(prev) => {
                    if prev == '?' {
                        // If we previously found a question mark then take whatever 'c'
                        // is (which may still be a question mark). This is then the only
                        // value that could possibly be used in this position
                        Some(c)
                    } else if c == '?' {
                        // If we found another question mark then keep whatever we
                        // had before (either a resolved value for the question mark
                        // or holding the question mark)
                        Some(prev)
                    } else if prev == c {
                        // Same character as before so no conflict
                        Some(prev)
                    } else {
                        // Conflict, no valid pattern can be created here
                        None
                    }
                }

                // We've hit a conflict previously so propagate it
                None => None,
            }
        })
}

impl IllegibleBarCode {
    const BAR_CODE_CHARS: &str = "roygbv?";

    // Attempt to resolve the barcode base on a set of rules
    fn resolve(&self) -> Option<BarCode> {
        // Find the shortest prefix, replacing ? with sensible guesses, from
        // the elements set as there is no point bringing in new values.
        for prefix_len in 1..=self.bar_code.len() {
            let pattern = &self.bar_code[0..prefix_len];

            // A little wasteful - we could probably stop early / avoid
            // allocation here with a little more effort
            let resolved: Option<String> = pattern
                .chars()
                .enumerate()
                .map(|(i, c)| {
                    match c {
                        '?' => {
                            // See if we can figure out what to replace this
                            // with. If this says it's a question mark then we should choose
                            // something already in the pattern because that could give us a single
                            // character pattern.
                            constant_over_bar_code(&self.bar_code, i, pattern.len())
                                .map(|p| if p == '?' { 'r' } else { p })
                        }
                        // Known colours stay
                        _ => Some(c),
                    }
                })
                .collect();

            if let Some(resolved_pattern) = resolved {
                // Found a suitable substituion check it works for the full pattern
                if test_instructions(&self.bar_code, &resolved_pattern) {
                    return Some(BarCode::new(
                        resolved_pattern.to_owned(),
                        self.bar_code.len(),
                    ));
                }
            }
        }

        None
    }
}

impl FromStr for IllegibleBarCode {
    type Err = Error;

    fn from_str(s: &str) -> Result<IllegibleBarCode> {
        if s.contains(|c| !IllegibleBarCode::BAR_CODE_CHARS.contains(c)) {
            bail!("barcode contains unexpected character(s)")
        } else {
            Ok(IllegibleBarCode {
                bar_code: s.to_string(),
            })
        }
    }
}

impl Display for IllegibleBarCode {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::result::Result<(), FmtError> {
        write!(f, "{}", self.bar_code)
    }
}

#[derive(PartialEq, Clone, Debug)]
struct BarCode {
    pattern: String,
    length: usize,
}

impl BarCode {
    fn new(pattern: String, length: usize) -> BarCode {
        BarCode { pattern, length }
    }

    fn instructions(&self) -> &str {
        &self.pattern
    }

    fn len(&self) -> usize {
        self.length
    }
}

impl Display for BarCode {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::result::Result<(), FmtError> {
        let expanded: String = self.pattern.chars().cycle().take(self.length).collect();
        write!(f, "{}", expanded)
    }
}

fn main() -> Result<()> {
    let input = std::fs::read_to_string("./inputs/day04.txt").context("failed to read input")?;

    let patterns: Result<Vec<BarCode>> = input
        .lines()
        .map(str::trim)
        .filter(|read_bar_code| !read_bar_code.is_empty())
        .map(|read_bar_code| {
            let bar_code: Result<BarCode> = read_bar_code
                .parse()
                .and_then(|illegible: IllegibleBarCode| {
                    illegible
                        .resolve()
                        .ok_or_else(|| anyhow!("failed to resolved barcode"))
                })
                .with_context(|| format!("bar_code {read_bar_code}"));
            bar_code
        })
        .collect();

    let patterns = patterns?;

    let total_min_length: usize = patterns
        .iter()
        .map(|bar_code| bar_code.instructions().len())
        .sum();
    println!("Total minimum length of patterns {total_min_length}");

    let single_bar_code: String = input
        .lines()
        .map(str::trim)
        .filter(|read_bar_code| !read_bar_code.is_empty())
        .collect();
    let bar_code: BarCode = IllegibleBarCode::from_str(&single_bar_code)
        .and_then(|illegible| {
            illegible
                .resolve()
                .ok_or_else(|| anyhow!("failed to resolved barcode"))
        })
        .with_context(|| format!("long bar code failed to resolve"))?;
    let full_bar_code_min_total_pattern = bar_code.instructions().len();
    println!("Minimum pattern length for full bar code: {full_bar_code_min_total_pattern}");

    Ok(())
}

#[cfg(test)]
mod day04tests {
    use super::*;
    use googletest::prelude::{eq, expect_that, gtest, some};

    #[gtest]
    fn part1_example1() {
        let bc: IllegibleBarCode = "rgbrgbrgbr".parse().expect("test input to be valid");
        expect_that!(bc.resolve(), some(eq(&BarCode::new("rgb".to_string(), 10))));
    }

    #[gtest]
    fn part1_example2() {
        let bc: IllegibleBarCode = "?rv".parse().expect("test input to be valid");
        expect_that!(bc.resolve(), some(eq(&BarCode::new("vr".to_string(), 3))));
    }

    #[gtest]
    fn part1_example3() {
        let bc: IllegibleBarCode = "o??v???y".parse().expect("test input to be valid");
        expect_that!(
            bc.resolve(),
            some(eq(&BarCode::new("oryvr".to_string(), 8)))
        );
    }

    #[gtest]
    fn part1_example4() {
        let bc: IllegibleBarCode = "??bg?v??".parse().expect("test input to be valid");
        expect_that!(bc.resolve(), some(eq(&BarCode::new("rvbg".to_string(), 8))));
    }

    #[gtest]
    fn part1_example5() {
        let bc: IllegibleBarCode = "??b?????".parse().expect("test input to be valid");
        expect_that!(bc.resolve(), some(eq(&BarCode::new("b".to_string(), 8))));
    }

    #[gtest]
    fn part1_example6() {
        let bc: IllegibleBarCode = "???".parse().expect("test input to be valid");
        expect_that!(bc.resolve(), some(eq(&BarCode::new("r".to_string(), 3))));
    }

    #[gtest]
    fn part1_one_char() {
        let bc: IllegibleBarCode = "ggggg".parse().expect("test input to be valid");
        expect_that!(bc.resolve(), some(eq(&BarCode::new("g".to_string(), 5))));
    }

    #[gtest]
    fn part2() {
        let bc: IllegibleBarCode =
            "rro???g?g?????r???????g???yy?v?o???vb?g???y??v?or????r?o????????r??v?r"
                .parse()
                .expect("test input to be valid");
        expect_that!(
            bc.resolve(),
            some(eq(&BarCode::new("rrovbrgogryyrvro".to_string(), 70)))
        );
    }
}
