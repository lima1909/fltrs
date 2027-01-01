use criterion::{criterion_group, criterion_main, Criterion};
use fltrs::ng::parser::ast::{Op, Value};
use fltrs::ng::parser::filter::{CheckError, Cmp, Filter, Filterable as Fltrable, TextCheck};
use fltrs::ng::parser::parser::{self};
use fltrs::ng::parser::parser_spp::{self};
use fltrs::{path_resolver, Filterable};

fn std_rust(c: &mut Criterion) {
    c.bench_function("std.Rust", |b| {
        b.iter(|| {
            assert_eq!(
                55,
                get_points()
                    .into_iter()
                    .filter(|p| p.x == 42 || p.name == "Point")
                    .count()
            );
        })
    });
}

fn query(c: &mut Criterion) {
    c.bench_function("query", |b| {
        b.iter(|| {
            assert_eq!(
                55,
                get_points()
                    .into_iter()
                    .filter(fltrs::query(r#"x = 42 or name = "Point""#).unwrap())
                    .count()
            );
        })
    });
}

fn query_ng(c: &mut Criterion) {
    c.bench_function("query_ng", |b| {
        b.iter(|| {
            let ast = parser::parse(r#"x = 42 or name = "Point""#).unwrap();
            let filter = Filter::<Point>::compile(&ast).unwrap();

            assert_eq!(
                55,
                get_points()
                    .into_iter()
                    .filter(|point| { filter.matches(point) })
                    .count()
            );
        })
    });
}

fn query_ng_spp(c: &mut Criterion) {
    c.bench_function("query_ng_spp", |b| {
        b.iter(|| {
            let ast = parser_spp::parse(r#"x = 42 or name = "Point""#).unwrap();
            let filter = Filter::<Point>::compile(&ast).unwrap();

            assert_eq!(
                55,
                get_points()
                    .into_iter()
                    .filter(|point| { filter.matches(point) })
                    .count()
            );
        })
    });
}

criterion_group!(benches, std_rust, query_ng, query_ng_spp, query);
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

// -------------------------
//TODO: i want e new impl for i64
// #[derive(Debug, PartialEq, Eq)]
// struct MyI64(i64);
//
// impl Fltrable for MyI64 {
//     type Check = MyI64;
//     const NAME: &'static str = "MyI64";
//
//     fn create_check(
//         _path: Option<&str>,
//         op: Op,
//         values: &[Value<'_>],
//     ) -> Result<Self::Check, CheckError> {
//         if !matches!(op, Op::Eq) {
//             return Err(CheckError::Op);
//         }
//
//         Ok(MyI64(i64::to(&values[0]).unwrap()))
//     }
//
//     #[inline]
//     fn matches(check: &Self::Check, item: &Self) -> bool {
//         check.0 == item.0
//     }
// }
// -------------------------

fn get_points() -> Vec<Point> {
    vec![
        Point {
            x: 43,
            name: String::from("Point"),
        },
        Point {
            x: 43,
            name: String::from("Bad"),
        },
        Point {
            x: 43,
            name: String::from("Point"),
        },
        Point {
            x: 43,
            name: String::from("Point"),
        },
        Point {
            x: 43,
            name: String::from("Bad"),
        },
        Point {
            x: 43,
            name: String::from("Point"),
        },
        Point {
            x: 43,
            name: String::from("Point"),
        },
        Point {
            x: 43,
            name: String::from("Bad"),
        },
        Point {
            x: 43,
            name: String::from("Point"),
        },
        Point {
            x: 43,
            name: String::from("Point"),
        },
        Point {
            x: 43,
            name: String::from("Bad"),
        },
        Point {
            x: 43,
            name: String::from("Point"),
        },
        Point {
            x: 43,
            name: String::from("Point"),
        },
        Point {
            x: 43,
            name: String::from("Bad"),
        },
        Point {
            x: 43,
            name: String::from("Point"),
        },
        Point {
            x: 43,
            name: String::from("Point"),
        },
        Point {
            x: 43,
            name: String::from("Bad"),
        },
        Point {
            x: 43,
            name: String::from("Point"),
        },
        Point {
            x: 43,
            name: String::from("Point"),
        },
        Point {
            x: 43,
            name: String::from("Bad"),
        },
        Point {
            x: 43,
            name: String::from("Point"),
        },
        Point {
            x: 43,
            name: String::from("Point"),
        },
        Point {
            x: 43,
            name: String::from("Bad"),
        },
        Point {
            x: 43,
            name: String::from("Point"),
        },
        Point {
            x: 43,
            name: String::from("Point"),
        },
        Point {
            x: 43,
            name: String::from("Bad"),
        },
        Point {
            x: 43,
            name: String::from("Point"),
        },
        Point {
            x: 43,
            name: String::from("Point"),
        },
        Point {
            x: 43,
            name: String::from("Bad"),
        },
        Point {
            x: 43,
            name: String::from("Point"),
        },
        Point {
            x: 43,
            name: String::from("Point"),
        },
        Point {
            x: 43,
            name: String::from("Bad"),
        },
        Point {
            x: 43,
            name: String::from("Point"),
        },
        Point {
            x: 43,
            name: String::from("Point"),
        },
        Point {
            x: 43,
            name: String::from("Bad"),
        },
        Point {
            x: 43,
            name: String::from("Point"),
        },
        Point {
            x: 4,
            name: String::from("Point"),
        },
        Point {
            x: 4,
            name: String::from("Bad"),
        },
        Point {
            x: 4,
            name: String::from("Point"),
        },
        Point {
            x: 4,
            name: String::from("Point"),
        },
        Point {
            x: 42,
            name: String::from("Bad"),
        },
        Point {
            x: 4,
            name: String::from("Point"),
        },
        Point {
            x: 4,
            name: String::from("Point"),
        },
        Point {
            x: 42,
            name: String::from("Bad"),
        },
        Point {
            x: 4,
            name: String::from("Point"),
        },
        Point {
            x: 42,
            name: String::from("Point"),
        },
        Point {
            x: 4,
            name: String::from("Bad"),
        },
        Point {
            x: 4,
            name: String::from("Point"),
        },
        Point {
            x: 4,
            name: String::from("Point"),
        },
        Point {
            x: 42,
            name: String::from("Bad"),
        },
        Point {
            x: 4,
            name: String::from("Point"),
        },
        Point {
            x: 4,
            name: String::from("Point"),
        },
        Point {
            x: 42,
            name: String::from("Bad"),
        },
        Point {
            x: 4,
            name: String::from("Point"),
        },
        Point {
            x: 4,
            name: String::from("Point"),
        },
        Point {
            x: 42,
            name: String::from("Bad"),
        },
        Point {
            x: 42,
            name: String::from("Point"),
        },
        Point {
            x: 42,
            name: String::from("Point"),
        },
        Point {
            x: 42,
            name: String::from("Bad"),
        },
        Point {
            x: 4,
            name: String::from("Point"),
        },
        Point {
            x: 4,
            name: String::from("Point"),
        },
        Point {
            x: 4,
            name: String::from("Bad"),
        },
        Point {
            x: 4,
            name: String::from("Point"),
        },
        Point {
            x: 4,
            name: String::from("Point"),
        },
        Point {
            x: 42,
            name: String::from("Bad"),
        },
        Point {
            x: 4,
            name: String::from("Point"),
        },
        Point {
            x: 4,
            name: String::from("Point"),
        },
        Point {
            x: 4,
            name: String::from("Bad"),
        },
        Point {
            x: 4,
            name: String::from("Point"),
        },
        Point {
            x: 4,
            name: String::from("Point"),
        },
        Point {
            x: 4,
            name: String::from("Bad"),
        },
        Point {
            x: 42,
            name: String::from("Point"),
        },
    ]
}
