use anyhow::{anyhow, bail};
use chumsky::{Parser, prelude::*, select};
use logos::Logos;
use scan_core::Time;
use scan_pmtl::{Ctl, Pmtl};

use crate::parser::rye::Token;

fn parser<'src>() -> impl Parser<'src, &'src [Token], Ctl<String>, extra::Err<Simple<'src, Token>>>
{
    let range = select! {
        Token::TimeBound(range) => range,
    };
    let mut ctl_path = Recursive::declare();
    let mut ctl = Recursive::declare();
    let once = just(Token::Once)
        .ignore_then(range.or_not())
        .then(ctl_path.clone())
        .map(|(bounds, pmtl)| Pmtl::Once(Box::new(pmtl), bounds.unwrap_or(0..=Time::MAX)))
        .labelled("once");
    let historically = just(Token::Historically)
        .ignore_then(range.or_not())
        .then(ctl_path.clone())
        .map(|(bounds, pmtl)| Pmtl::Historically(Box::new(pmtl), bounds.unwrap_or(0..=Time::MAX)))
        .labelled("historically");
    let since = ctl_path
        .clone()
        .then_ignore(just(Token::Since))
        .then(range.or_not())
        .then(ctl_path.clone())
        .map(|((lhs, range), rhs)| {
            Pmtl::Since(Box::new((lhs, rhs)), range.unwrap_or(0..=Time::MAX))
        })
        .labelled("since");
    let pmtl_atom = select! {
        Token::True => Pmtl::True,
        Token::False => Pmtl::False,
    }
    .labelled("atomic predicate")
    .or(ctl_path
        .clone()
        .delimited_by(just(Token::LParen), just(Token::RParen)))
    .or(ctl.clone().map(Pmtl::Atom));
    let not = just(Token::Not)
        .ignored()
        .repeated()
        .at_least(1)
        .foldr(pmtl_atom.clone(), |_, pmtl| Pmtl::Not(Box::new(pmtl)))
        .labelled("negation")
        .or(pmtl_atom);
    let conjunction = not
        .clone()
        .separated_by(just(Token::And))
        .at_least(2)
        .collect::<Box<[Pmtl<_>]>>()
        .map(Pmtl::And)
        .labelled("conjunction")
        .or(not);
    let disjunction = conjunction
        .clone()
        .separated_by(just(Token::Or))
        .at_least(2)
        .collect::<Box<[Pmtl<_>]>>()
        .map(Pmtl::Or)
        .labelled("disjunction")
        .or(conjunction);
    let implication = disjunction
        .clone()
        .foldl(
            just(Token::Implies)
                .ignore_then(disjunction.clone())
                .repeated(),
            |lhs, rhs| Pmtl::Implies(Box::new((lhs, rhs))),
        )
        .labelled("implication")
        .or(disjunction);

    let all = just(Token::All)
        .ignore_then(ctl_path.clone())
        .map(|pmtl| Ctl::All(Box::new(pmtl)))
        .labelled("universal quantifier");
    let exist = just(Token::Exist)
        .ignore_then(ctl_path.clone())
        .map(|pmtl| Ctl::Exist(Box::new(pmtl)))
        .labelled("existential quantifier");
    let ctl_atom = select! {
        Token::Predicate(atom) => Ctl::Atom(atom),
    }
    .or(ctl
        .clone()
        .delimited_by(just(Token::LParen), just(Token::RParen)));

    ctl_path.define(choice((implication, once, historically, since)));
    // .labelled("path formula");
    ctl.define(choice((all, exist, ctl_atom)));
    choice((ctl, ctl_path.map(|pmtl| Ctl::All(Box::new(pmtl))))).then_ignore(end())
}

pub fn parse(input: &str) -> anyhow::Result<Ctl<String>> {
    //creates a lexer instance from the input
    let lexer = Token::lexer(input);

    //splits the input into tokens, using the lexer
    let mut tokens = vec![];
    for (token, _span) in lexer.spanned() {
        match token {
            Ok(token) => tokens.push(token),
            Err(e) => {
                bail!(e);
            }
        }
    }

    //parses the tokens to construct an AST
    parser()
        .parse(&tokens)
        .into_result()
        .map_err(|_err| anyhow!("failed parsing Rye expression"))
}

// #[cfg(test)]
// mod test {
//     use scan_core::TimeRange;
//     use scan_ctl::*;

//     use super::parse;

//     #[test]
//     fn not() {
//         let not = parse("not { var > 10 }").expect("parse formula");
//         assert!(matches!(not, Ctl::Not(_)));
//         if let Ctl::Not(atom) = not {
//             assert!(matches!(*atom, Ctl::Atom(_)));
//             if let Ctl::Atom(pred) = *atom {
//                 assert_eq!(pred, "var > 10".to_string());
//             } else {
//                 unreachable!();
//             }
//         } else {
//             unreachable!();
//         }
//     }

//     #[test]
//     fn bounded_once() {
//         let once = parse("P[0:1] { var > 10 }").expect("parse formula");
//         assert!(matches!(once, Ctl::Once(..)));
//         if let Ctl::Once(atom, range) = once {
//             assert_eq!(range, TimeRange::new(0u32..=1));
//             assert!(matches!(*atom, Ctl::Atom(_)));
//             if let Ctl::Atom(pred) = *atom {
//                 assert_eq!(pred, "var > 10".to_string());
//             } else {
//                 unreachable!();
//             }
//         }
//     }

//     #[test]
//     fn low_bounded_once() {
//         let once = parse("P[1:] { var > 10 }").expect("parse formula");
//         assert!(matches!(once, Ctl::Once(..)));
//         if let Ctl::Once(atom, range) = once {
//             assert_eq!(range, TimeRange::new(1..));
//             assert!(matches!(*atom, Ctl::Atom(_)));
//             if let Ctl::Atom(pred) = *atom {
//                 assert_eq!(pred, "var > 10".to_string());
//             } else {
//                 unreachable!();
//             }
//         }
//     }

//     #[test]
//     fn bounded_historically() {
//         let once = parse("H[0:1] { var > 10 }").expect("parse formula");
//         assert!(matches!(once, Ctl::Historically(..)));
//         if let Ctl::Historically(atom, range) = once {
//             assert_eq!(range, TimeRange::new(0..=1));
//             assert!(matches!(*atom, Ctl::Atom(_)));
//             if let Ctl::Atom(pred) = *atom {
//                 assert_eq!(pred, "var > 10".to_string());
//             } else {
//                 unreachable!();
//             }
//         }
//     }

//     #[test]
//     fn up_bounded_historically() {
//         let once = parse("H[:1] { var > 10 }").expect("parse formula");
//         assert!(matches!(once, Ctl::Historically(..)));
//         if let Ctl::Historically(atom, range) = once {
//             assert_eq!(range, TimeRange::new(..=1));
//             assert!(matches!(*atom, Ctl::Atom(_)));
//             if let Ctl::Atom(pred) = *atom {
//                 assert_eq!(pred, "var > 10".to_string());
//             } else {
//                 unreachable!();
//             }
//         }
//     }

//     #[test]
//     fn unbounded_once() {
//         let once = parse("P { var > 10 }").expect("parse formula");
//         assert!(matches!(once, Ctl::Once(..)));
//         if let Ctl::Once(atom, range) = once {
//             assert_eq!(range, TimeRange::new(..));
//             assert!(matches!(*atom, Ctl::Atom(_)));
//             if let Ctl::Atom(pred) = *atom {
//                 assert_eq!(pred, "var > 10".to_string());
//             } else {
//                 unreachable!();
//             }
//         }
//     }

//     #[test]
//     fn unbounded_historically() {
//         let once = parse("H { var > 10 }").expect("parse formula");
//         assert!(matches!(once, Ctl::Historically(..)));
//         if let Ctl::Historically(atom, range) = once {
//             assert_eq!(range, TimeRange::new(..));
//             assert!(matches!(*atom, Ctl::Atom(_)));
//             if let Ctl::Atom(pred) = *atom {
//                 assert_eq!(pred, "var > 10".to_string());
//             } else {
//                 unreachable!();
//             }
//         }
//     }

//     #[test]
//     fn historically_once() {
//         let historically = parse("H[0:1] P[2:3] { var > 10 }").expect("parse formula");
//         assert!(matches!(historically, Ctl::Historically(..)));
//         if let Ctl::Historically(once, range) = historically {
//             assert_eq!(range, TimeRange::new(0..=1));
//             assert!(matches!(*once, Ctl::Once(..)));
//             if let Ctl::Once(_, range) = *once {
//                 assert_eq!(range, TimeRange::new(2..=3));
//             }
//         } else {
//             unreachable!();
//         }
//     }

//     #[test]
//     fn once_historically() {
//         let once = parse("P[2:3] H[:1] { var > 10 }").expect("parse formula");
//         assert!(matches!(once, Ctl::Once(..)));
//         if let Ctl::Once(historically, range) = once {
//             assert_eq!(range, TimeRange::new(2..=3));
//             assert!(matches!(*historically, Ctl::Historically(..)));
//             if let Ctl::Historically(_, range) = *historically {
//                 assert_eq!(range, TimeRange::new(..=1));
//             }
//         } else {
//             unreachable!();
//         }
//     }

//     #[test]
//     fn since() {
//         let since =
//             parse("not { var > 10 } since[2:10] { other_var == 1 }").expect("parse formula");
//         assert!(matches!(since, Ctl::Since(..)));
//         if let Ctl::Since(args, range) = since {
//             assert_eq!(range, TimeRange::new(2..=10));
//             let (lhs, rhs) = *args;
//             assert!(matches!(lhs, Ctl::Not(_)));
//             assert!(matches!(rhs, Ctl::Atom(_)));
//         }
//     }
// }
