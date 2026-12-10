//! Checking a placement: every cell on sites of a row, turned as the row
//! allows, overlapping nothing; every pin on the chip's edge area, on its
//! own metal

use super::design::{Design, Status};
use super::lef::Lef;

/// What is wrong with a placement, one message per defect (none when it
/// is legal). At most `LIMIT` messages of a kind are spelled out.
pub fn check(design: &Design, lef: &Lef) -> Vec<String> {
    const LIMIT: usize = 20;
    let mut found: Vec<String> = Vec::new();
    let mut counts = [0usize; 5];
    let mut report = |kind: usize, message: String, found: &mut Vec<String>| {
        counts[kind] += 1;
        if counts[kind] <= LIMIT {
            found.push(message);
        }
    };

    // Components by row, for the overlap check
    let mut in_row: Vec<Vec<usize>> = vec![Vec::new(); design.rows.len()];
    for (index, c) in design.components.iter().enumerate() {
        if c.status == Status::Unplaced {
            report(0, format!("`{}` is not placed", c.name), &mut found);
            continue;
        }
        let row = design
            .rows
            .iter()
            .position(|r| r.y == c.y && c.x >= r.x && c.x + c.width <= r.end());
        let Some(row) = row else {
            report(
                1,
                format!("`{}` at ({}, {}) is not within a row", c.name, c.x, c.y),
                &mut found,
            );
            continue;
        };
        let r = &design.rows[row];
        in_row[row].push(index);
        if (c.x - r.x) % r.step != 0 {
            report(
                1,
                format!("`{}` at x {} is not on a site of {}", c.name, c.x, r.name),
                &mut found,
            );
        }
        if c.height != r.height {
            report(
                1,
                format!("`{}` is not as high as {}", c.name, r.name),
                &mut found,
            );
        }
        let symmetry = lef.macros.get(&c.cell).map(|m| m.symmetry.as_slice());
        let has = |s: &str| symmetry.is_some_and(|all| all.iter().any(|x| x == s));
        let turned_as_row =
            c.orient.is_upside_down() == r.orient.is_upside_down() && !c.orient.is_quarter_turn();
        let mirrored = c.orient.is_mirrored() != r.orient.is_mirrored();
        if !turned_as_row || (mirrored && !has("Y")) {
            report(
                2,
                format!(
                    "`{}` is turned {} in {}, a row turned {}",
                    c.name,
                    c.orient.name(),
                    r.name,
                    r.orient.name()
                ),
                &mut found,
            );
        }
    }
    for (row, members) in in_row.iter_mut().enumerate() {
        members.sort_by_key(|&i| (design.components[i].x, i));
        for pair in members.windows(2) {
            let (a, b) = (&design.components[pair[0]], &design.components[pair[1]]);
            if a.x + a.width > b.x {
                report(
                    3,
                    format!(
                        "`{}` and `{}` overlap in {}",
                        a.name, b.name, design.rows[row].name
                    ),
                    &mut found,
                );
            }
        }
    }

    let (x0, y0, x1, y1) = design.die;
    // Layer, rectangle, pin name
    type Shape<'a> = (&'a str, (i64, i64, i64, i64), &'a str);
    let mut shapes: Vec<Shape> = Vec::new();
    for pin in &design.pins {
        if !pin.placed {
            report(4, format!("pin `{}` is not placed", pin.name), &mut found);
            continue;
        }
        let shape = (
            pin.x + pin.shape.0,
            pin.y + pin.shape.1,
            pin.x + pin.shape.2,
            pin.y + pin.shape.3,
        );
        if shape.0 < x0 || shape.1 < y0 || shape.2 > x1 || shape.3 > y1 {
            report(
                4,
                format!("pin `{}` reaches outside the die", pin.name),
                &mut found,
            );
        }
        shapes.push((pin.layer.as_str(), shape, pin.name.as_str()));
    }
    shapes.sort();
    for (i, a) in shapes.iter().enumerate() {
        for b in shapes[i + 1..]
            .iter()
            .take_while(|b| b.0 == a.0 && b.1 .0 < a.1 .2)
        {
            if a.1 .1 < b.1 .3 && b.1 .1 < a.1 .3 {
                report(
                    4,
                    format!("pins `{}` and `{}` overlap", a.2, b.2),
                    &mut found,
                );
            }
        }
    }

    const KINDS: [&str; 5] = [
        "unplaced cells",
        "cells off the rows",
        "cells turned wrongly",
        "overlaps",
        "pin defects",
    ];
    for (kind, count) in counts.iter().enumerate() {
        if *count > LIMIT {
            found.push(format!("{} more {}", count - LIMIT, KINDS[kind]));
        }
    }
    found
}
