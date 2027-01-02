use criterion::{criterion_group, criterion_main, Criterion};
use fltrs::ng::parser::ast::{FromValue, Op, Value};
use fltrs::ng::parser::filter::{
    CheckError, Checker, Cmp, Filter, Filterable as Fltrable, TextCheck,
};
use fltrs::ng::parser::parser::{self};
use fltrs::ng::parser::parser_spp::{self};
use fltrs::{path_resolver, Filterable};

/// `x = 42 or name = "Point"`: std Rust, both parsers of ng and the old query.
fn query_point(c: &mut Criterion) {
    const QUERY: &str = r#"x = 42 or name = "Point""#;
    let points = &get_points();

    // boxing, because the rust compile optiomize the Point string
    use std::hint::black_box;
    c.bench_function("std.Rust", |b| {
        let x = black_box(42);
        let name = black_box(String::from("Point"));

        b.iter(|| {
            assert_eq!(
                HITS,
                black_box(points)
                    .iter()
                    .filter(|p| p.x == *black_box(&x) || p.name == *black_box(&name))
                    .count()
            );
        })
    });

    c.bench_function("query_ng", |b| {
        b.iter(|| {
            let ast = parser::parse(QUERY).unwrap();
            let filter = Filter::<Point>::compile(&ast).unwrap();

            assert_eq!(
                HITS,
                points.iter().filter(|point| filter.matches(point)).count()
            );
        })
    });

    c.bench_function("query_ng_spp", |b| {
        b.iter(|| {
            let ast = parser_spp::parse(QUERY).unwrap();
            let filter = Filter::<Point>::compile(&ast).unwrap();

            assert_eq!(
                HITS,
                points.iter().filter(|point| filter.matches(point)).count()
            );
        })
    });

    c.bench_function("query_fltrs", |b| {
        b.iter(|| {
            assert_eq!(
                HITS,
                points
                    .iter()
                    .filter(fltrs::query_ref(QUERY).unwrap())
                    .count()
            );
        })
    });
}

/// Only `name = "Point"`: with the check of the `Point` and with the check [`NameEq`].
fn query_point_name_only(c: &mut Criterion) {
    const QUERY: &str = r#"name = "Point""#;
    let points = &get_points();

    c.bench_function("std.Rust name", |b| {
        b.iter(|| {
            assert_eq!(
                NAME_HITS,
                points.iter().filter(|p| p.name == "Point").count()
            );
        })
    });

    c.bench_function("query_ng name", |b| {
        b.iter(|| {
            let ast = parser::parse(QUERY).unwrap();
            let filter = Filter::<Point>::compile(&ast).unwrap();

            assert_eq!(
                NAME_HITS,
                points.iter().filter(|point| filter.matches(point)).count()
            );
        })
    });

    c.bench_function("query_ng name (NameEq)", |b| {
        b.iter(|| {
            let ast = parser::parse(QUERY).unwrap();
            let filter = Filter::<Point, NameEq>::compile(&ast).unwrap();

            assert_eq!(
                NAME_HITS,
                points.iter().filter(|point| filter.matches(point)).count()
            );
        })
    });
}

criterion_group!(benches, query_point, query_point_name_only);
criterion_main!(benches);

struct Point {
    name: String,
    x: i32,
}

path_resolver!(Point: name, x);

enum PointCheck {
    Name(TextCheck),
    // Name(Cmp<String>),
    X(Cmp<i64>),
}

impl Fltrable for Point {
    type Check = PointCheck;
    const NAME: &'static str = "Point";

    fn create_check(
        path: Option<&str>,
        op: Op,
        values: &[Value<'_>],
    ) -> Result<Self::Check, CheckError> {
        match path {
            Some("name") => Ok(PointCheck::Name(String::create_check(None, op, values)?)),
            // Some("name") => Ok(PointCheck::Name(Cmp::new(op, values)?)),
            Some("x") => Ok(PointCheck::X(i32::create_check(None, op, values)?)),
            _ => Err(CheckError::Path),
        }
    }

    #[inline(always)]
    fn matches(check: &Self::Check, item: &Self) -> bool {
        match check {
            PointCheck::Name(check) => String::matches(check, &item.name),
            // PointCheck::Name(check) => check.matches(&item.name),
            PointCheck::X(check) => i32::matches(check, &item.x),
        }
    }
}

/// A check only for `name = '...'`: every other path and every other operator is an error.
///
/// It is a second check for the `Point` (next to its `Filterable`), so it is a `Checker`.
struct NameEq;

impl Checker<Point> for NameEq {
    /// The value of the query: there is no enum, because there is only one comparison.
    type Check = Box<str>;
    const NAME: &'static str = "Point";

    fn create_check(
        path: Option<&str>,
        op: Op,
        values: &[Value<'_>],
    ) -> Result<Self::Check, CheckError> {
        if path != Some("name") {
            return Err(CheckError::Path);
        }
        if op != Op::Eq {
            return Err(CheckError::Op);
        }
        values
            .first()
            .and_then(FromValue::to)
            .ok_or(CheckError::Value(0))
    }

    #[inline]
    fn matches(check: &Self::Check, item: &Point) -> bool {
        *item.name == **check
    }
}

/// The number of the points of the benchmark.
const POINTS: usize = 1000;
/// The number of the points with `x = 42 or name = "Point"`.
const HITS: usize = 733;
/// The number of the points with `name = "Point"`.
const NAME_HITS: usize = 667;

/// Every third point has the name "Bad" and every fifth point has `x = 42`.
fn get_points() -> Vec<Point> {
    (0..POINTS)
        .map(|i| Point {
            x: if i % 5 == 0 { 42 } else { 4 },
            name: String::from(if i % 3 == 1 { "Bad" } else { "Point" }),
        })
        .collect()
}
