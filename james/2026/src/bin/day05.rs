use anyhow::{Context, Error, Result, bail};
use std::collections::HashSet;

#[derive(Clone, Copy, PartialEq, Debug)]
enum Button {
    Append(i32),
    Multiply(i32),
    Divide(i32),
    Replace(i32, i32),
    Octal,
    Backspace,
}

impl Button {
    fn apply(&self, v: i32) -> i32 {
        use Button::*;

        let new_v = match self {
            Append(amnt) => {
                // Implement append by left shifting (in base 10) and then adding the appended value
                let shift = amnt / 10 + 1;
                v * (10i32.pow(shift.try_into().unwrap())) + amnt
            }
            Multiply(amnt) => v * amnt,
            Divide(amnt) => v / amnt,
            Replace(from, to) => {
                // Very silly - go through a string to do a replacement
                let from = format!("{}", from).chars().next().unwrap();
                let to = format!("{}", to).chars().next().unwrap();
                let str_num: String = format!("{}", v)
                    .chars()
                    .map(|c| if c == from { to } else { c })
                    .collect();
                str_num.parse().unwrap()
            }
            Octal => format!("{:o}", v).parse().unwrap(),
            Backspace => v / 10,
        };

        if new_v > 9999 { v } else { new_v }
    }
}

impl std::str::FromStr for Button {
    type Err = Error;

    fn from_str(s: &str) -> std::result::Result<Self, Self::Err> {
        let inner = s.trim_start_matches('[').trim_end_matches(']');

        if inner.is_empty() {
            bail!("Empty instruction");
        }

        if inner == "oct" {
            Ok(Button::Octal)
        } else if inner == "bksp" {
            Ok(Button::Backspace)
        } else if inner.starts_with('/') {
            let (_, divisor) = inner.split_at(1);
            let divisor = divisor.parse().context("failed to parse divisor")?;
            Ok(Button::Divide(divisor))
        } else if inner.starts_with('*') {
            let (_, multiplier) = inner.split_at(1);
            let multiplier = multiplier.parse().context("failed to parse multiplier")?;
            Ok(Button::Multiply(multiplier))
        } else if inner.contains("->") {
            let (from, to) = inner
                .split_once("->")
                .context("failed to parse replacement")?;
            Ok(Button::Replace(from.parse()?, to.parse()?))
        } else {
            Ok(Button::Append(inner.parse()?))
        }
    }
}

fn accumulate_reachable(
    mut acc: Vec<i32>,
    buttons: &[Button],
    display_value: i32,
    depth: usize,
) -> Vec<i32> {
    for btn in buttons {
        // Apply each button, record that as a result then if this isn't depth 0
        // call another layer of this function to collect more
        let maybe_new = btn.apply(display_value);

        acc.push(maybe_new);

        if depth > 0 {
            acc = accumulate_reachable(acc, buttons, maybe_new, depth - 1);
        }
    }

    acc
}

fn distinct_reachable(buttons: &[Button], depth: usize) -> Vec<i32> {
    let reachable: Vec<i32> = Vec::with_capacity(256);

    // Need to offset here because depth == 0 is still a layer
    let mut reachable = accumulate_reachable(reachable, buttons, 0, depth - 1);
    reachable.sort();
    reachable.dedup();

    reachable
}

fn all_distinct(seen: &mut HashSet<i32>, buttons: &[Button], display_value: i32) {
    if !seen.insert(display_value) {
        // Seen this value before wil all buttons avaiable so we've explored
        // this value already and can cut short here
        return;
    }

    // Not seen this as a start value before so try all possibilties
    for btn in buttons {
        let new_display_value = btn.apply(display_value);

        all_distinct(seen, buttons, new_display_value);
    }
}

fn all_distinct_reachable(buttons: &[Button]) -> Vec<i32> {
    let mut seen: HashSet<i32> = HashSet::new();

    all_distinct(&mut seen, buttons, 0);

    seen.into_iter().collect()
}

fn main() -> Result<()> {
    let input = std::fs::read_to_string("./inputs/day05.txt").context("failed to read input")?;
    let buttons: Result<Vec<Button>> = input.split_whitespace().map(str::parse).collect();
    let buttons = buttons.context("failed to parse buttons")?;

    let reachable = distinct_reachable(&buttons, 3);
    let sum: i32 = reachable.into_iter().sum();
    println!("Sum of reachable depth 3: {sum}");

    let all_reachable = all_distinct_reachable(&buttons);
    let all_reachable_sum: i32 = all_reachable.into_iter().sum();
    println!("Sum of all reachable: {all_reachable_sum}");

    Ok(())
}

#[cfg(test)]
mod day05tests {
    use super::*;
    use googletest::prelude::{eq, expect_that, gtest, ok};

    #[gtest]
    fn test_append() {
        expect_that!(Button::Append(1).apply(0), eq(1));
        expect_that!(Button::Append(1).apply(1), eq(11));
        expect_that!(Button::Append(12).apply(5), eq(512));
    }

    #[gtest]
    fn test_multiply() {
        expect_that!(Button::Multiply(11).apply(0), eq(0));
        expect_that!(Button::Multiply(11).apply(123), eq(1353));
    }

    #[gtest]
    fn test_divide() {
        expect_that!(Button::Divide(7).apply(118), eq(16));
        expect_that!(Button::Divide(7).apply(16), eq(2));
    }

    #[gtest]
    fn test_replace() {
        expect_that!(Button::Replace(1, 8).apply(101), eq(808));
        expect_that!(Button::Replace(0, 8).apply(0), eq(8));
    }

    #[gtest]
    fn test_octal() {
        expect_that!(Button::Octal.apply(123), eq(173));
        expect_that!(Button::Octal.apply(173), eq(255));
    }

    #[gtest]
    fn test_backspace() {
        expect_that!(Button::Backspace.apply(26), eq(2));
        expect_that!(Button::Backspace.apply(2), eq(0));
        expect_that!(Button::Backspace.apply(0), eq(0));
    }

    #[gtest]
    fn test_over_9999() {
        expect_that!(Button::Append(1).apply(9999), eq(9999));
        expect_that!(Button::Append(1).apply(1111), eq(1111));
        expect_that!(Button::Append(9).apply(123), eq(1239));

        expect_that!(Button::Multiply(8).apply(1250), eq(1250));
        expect_that!(Button::Multiply(2).apply(5000), eq(5000));
    }

    #[gtest]
    fn test_parse() {
        let parsed: Result<Button> = "[3]".parse();
        expect_that!(parsed, ok(eq(&Button::Append(3))));

        let parsed: Result<Button> = "[15]".parse();

        expect_that!(parsed, ok(eq(&Button::Append(15))));

        let parsed: Result<Button> = "[*7]".parse();
        expect_that!(parsed, ok(eq(&Button::Multiply(7))));

        let parsed: Result<Button> = "[*71]".parse();
        expect_that!(parsed, ok(eq(&Button::Multiply(71))));

        let parsed: Result<Button> = "[/2]".parse();
        expect_that!(parsed, ok(eq(&Button::Divide(2))));

        let parsed: Result<Button> = "[/91]".parse();
        expect_that!(parsed, ok(eq(&Button::Divide(91))));

        let parsed: Result<Button> = "[1->2]".parse();
        expect_that!(parsed, ok(eq(&Button::Replace(1, 2))));

        let parsed: Result<Button> = "[oct]".parse();
        expect_that!(parsed, ok(eq(&Button::Octal)));

        let parsed: Result<Button> = "[bksp]".parse();
        expect_that!(parsed, ok(eq(&Button::Backspace)));
    }

    #[gtest]
    fn test_part_1() {
        let buttons: Result<Vec<Button>> = "[9] [*9] [/2] [1->9] [oct] [bksp]"
            .split_whitespace()
            .map(str::parse)
            .collect();
        let buttons = buttons.unwrap();

        let sum: i32 = distinct_reachable(&buttons, 3).into_iter().sum();

        expect_that!(sum, eq(4268));
    }

    #[gtest]
    fn test_part_2() {
        let buttons: Result<Vec<Button>> = "[9] [*9] [/2] [1->9] [oct] [bksp]"
            .split_whitespace()
            .map(str::parse)
            .collect();
        let buttons = buttons.unwrap();

        let sum: i32 = all_distinct_reachable(&buttons).into_iter().sum();

        expect_that!(sum, eq(35332647));
    }
}
