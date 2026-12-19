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
    let mut ctl = Recursive::declare();
    let ctl_path = recursive(|ctl_path| {
        let atom = select! {
            Token::True => Pmtl::True,
            Token::False => Pmtl::False,
        }
        .labelled("atomic predicate")
        .or(ctl_path
            .clone()
            .delimited_by(just(Token::LParen), just(Token::RParen)))
        .or(ctl.clone().map(Pmtl::Atom));
        let unary = recursive(|unary| {
            let once = just(Token::Once)
                .ignore_then(range.or_not())
                .then(unary.clone())
                .map(|(bounds, pmtl)| Pmtl::Once(Box::new(pmtl), bounds.unwrap_or(0..=Time::MAX)))
                .labelled("once");
            let historically = just(Token::Historically)
                .ignore_then(range.or_not())
                .then(unary.clone())
                .map(|(bounds, pmtl)| {
                    Pmtl::Historically(Box::new(pmtl), bounds.unwrap_or(0..=Time::MAX))
                })
                .labelled("historically");
            let not = just(Token::Not)
                .ignore_then(unary.clone())
                .map(|ctl| Pmtl::Not(Box::new(ctl)))
                .labelled("negation");
            choice((atom, once, historically, not))
        });
        let since = unary
            .clone()
            .foldl(
                just(Token::Since)
                    .ignore_then(range.or_not())
                    .then(unary)
                    .repeated(),
                |lhs, (range, rhs)| {
                    Pmtl::Since(Box::new((lhs, rhs)), range.unwrap_or(0..=Time::MAX))
                },
            )
            .labelled("since");
        let conjunction = since
            .clone()
            .separated_by(just(Token::And))
            .at_least(2)
            .collect::<Box<[Pmtl<_>]>>()
            .map(Pmtl::And)
            .labelled("conjunction")
            .or(since);
        let disjunction = conjunction
            .clone()
            .separated_by(just(Token::Or))
            .at_least(2)
            .collect::<Box<[Pmtl<_>]>>()
            .map(Pmtl::Or)
            .labelled("disjunction")
            .or(conjunction);

        disjunction
            .clone()
            .foldl(
                just(Token::Implies).ignore_then(disjunction).repeated(),
                |lhs, rhs| Pmtl::Implies(Box::new((lhs, rhs))),
            )
            .labelled("implication")
    });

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

    // ctl_path.define(choice((disjunction, once, historically, since)));
    // ctl_path.define(choice((implication, once, historically, since)));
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

#[cfg(test)]
mod test {
    use super::*;

    use super::parse;

    #[test]
    fn not() {
        let all = parse("all not { var }").expect("parse formula");
        if let Ctl::All(not) = all
            && let Pmtl::Not(atom) = not.as_ref()
        {
            assert!(matches!(atom.as_ref(), &Pmtl::Atom(_)));
            if let Pmtl::Atom(Ctl::Atom(pred)) = atom.as_ref() {
                assert_eq!(pred.as_str(), "var");
            } else {
                panic!("wrong parsing");
            }
        } else {
            panic!("wrong parsing");
        }
    }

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

    #[test]
    fn historically_once() {
        let all = parse("all H[0:1] exist P[2:3] { var > 10 }").expect("parse formula");
        if let Ctl::All(historically) = all
            && let Pmtl::Historically(exist, range) = historically.as_ref()
        {
            assert_eq!(*range, 0..=1);
            if let Pmtl::Atom(Ctl::Exist(once)) = exist.as_ref()
                && let Pmtl::Once(_, range) = once.as_ref()
            {
                assert_eq!(*range, 2..=3);
            } else {
                panic!("wrong parsing of exist once");
            }
        } else {
            panic!("wrong parsing of all historically");
        }
    }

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
}
