use std::ops::RangeInclusive;

use anyhow::{anyhow, bail};
use chumsky::{IterParser, Parser, prelude::*, select};
use logos::Logos;
use scan_core::Time;
use scan_pmtl::Pmtl;

#[derive(Logos, Debug, PartialEq, Eq, Hash, Clone)]
#[logos(skip r"[ \t\n]+")]
#[logos(error = String)]
pub(crate) enum Token {
    #[token("true")]
    #[token("True")]
    True,

    #[token("false")]
    #[token("False")]
    False,

    #[token("A")]
    #[token("all")]
    All,

    #[token("E")]
    #[token("exist")]
    Exist,

    #[token("P")]
    #[token("once")]
    Once,

    #[token("H")]
    #[token("historically")]
    Historically,

    #[token("S")]
    #[token("since")]
    Since,

    #[token("&&")]
    #[token("and")]
    And,

    #[token("||")]
    #[token("or")]
    Or,

    #[token("!")]
    #[token("not")]
    Not,

    #[token("->")]
    #[token("implies")]
    Implies,

    #[token("(")]
    LParen,

    #[token(")")]
    RParen,

    #[regex(r#"\[[0-9]*:[0-9]*\]"#, |lex| {
        let (lhs, rhs) = lex.slice().strip_circumfix("[", "]").unwrap().split_once(":").unwrap();
        let lb = lhs.parse::<Time>().unwrap_or(0);
        let ub = rhs.parse::<Time>().unwrap_or(Time::MAX);
        lb..=ub
    })]
    TimeBound(RangeInclusive<Time>),

    #[regex(r#"\{[^{}]*\}"#, |lex| lex.slice().strip_circumfix("{", "}").unwrap().trim().to_owned())]
    Predicate(String),
}

pub(super) fn parser<'src>()
-> impl Parser<'src, &'src [Token], Pmtl<String>, extra::Err<Simple<'src, Token>>> + Clone {
    let range = select! {
        Token::TimeBound(range) => range,
    };
    let pmtl = recursive(|pmtl| {
        let atom = select! {
            Token::Predicate(pred) => Pmtl::Atom(pred),
            Token::True => Pmtl::True,
            Token::False => Pmtl::False,
        }
        .labelled("atomic predicate")
        .or(pmtl
            .clone()
            .delimited_by(just(Token::LParen), just(Token::RParen)));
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

    pmtl.then_ignore(end())
}

pub fn parse(input: &str) -> anyhow::Result<Pmtl<String>> {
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
    use scan_core::Time;
    use scan_pmtl::*;

    use super::parse;

    #[test]
    fn not() {
        let not = parse("not { var > 10 }").expect("parse formula");
        assert!(matches!(not, Pmtl::Not(_)));
        if let Pmtl::Not(atom) = not {
            assert!(matches!(*atom, Pmtl::Atom(_)));
            if let Pmtl::Atom(pred) = *atom {
                assert_eq!(pred, "var > 10".to_string());
            } else {
                unreachable!();
            }
        } else {
            unreachable!();
        }
    }

    #[test]
    fn bounded_once() {
        let once = parse("P[0:1] { var > 10 }").expect("parse formula");
        assert!(matches!(once, Pmtl::Once(..)));
        if let Pmtl::Once(atom, range) = once {
            assert_eq!(range, 0u32..=1);
            assert!(matches!(*atom, Pmtl::Atom(_)));
            if let Pmtl::Atom(pred) = *atom {
                assert_eq!(pred, "var > 10".to_string());
            } else {
                unreachable!();
            }
        }
    }

    #[test]
    fn low_bounded_once() {
        let once = parse("P[1:] { var > 10 }").expect("parse formula");
        assert!(matches!(once, Pmtl::Once(..)));
        if let Pmtl::Once(atom, range) = once {
            assert_eq!(range, 1..=Time::MAX);
            assert!(matches!(*atom, Pmtl::Atom(_)));
            if let Pmtl::Atom(pred) = *atom {
                assert_eq!(pred, "var > 10".to_string());
            } else {
                unreachable!();
            }
        }
    }

    #[test]
    fn bounded_historically() {
        let once = parse("H[0:1] { var > 10 }").expect("parse formula");
        assert!(matches!(once, Pmtl::Historically(..)));
        if let Pmtl::Historically(atom, range) = once {
            assert_eq!(range, 0..=1);
            assert!(matches!(*atom, Pmtl::Atom(_)));
            if let Pmtl::Atom(pred) = *atom {
                assert_eq!(pred, "var > 10".to_string());
            } else {
                unreachable!();
            }
        }
    }

    #[test]
    fn up_bounded_historically() {
        let once = parse("H[:1] { var > 10 }").expect("parse formula");
        assert!(matches!(once, Pmtl::Historically(..)));
        if let Pmtl::Historically(atom, range) = once {
            assert_eq!(range, 0..=1);
            assert!(matches!(*atom, Pmtl::Atom(_)));
            if let Pmtl::Atom(pred) = *atom {
                assert_eq!(pred, "var > 10".to_string());
            } else {
                unreachable!();
            }
        }
    }

    #[test]
    fn unbounded_once() {
        let once = parse("P { var > 10 }").expect("parse formula");
        assert!(matches!(once, Pmtl::Once(..)));
        if let Pmtl::Once(atom, range) = once {
            assert_eq!(range, 0..=Time::MAX);
            assert!(matches!(*atom, Pmtl::Atom(_)));
            if let Pmtl::Atom(pred) = *atom {
                assert_eq!(pred, "var > 10".to_string());
            } else {
                unreachable!();
            }
        }
    }

    #[test]
    fn unbounded_historically() {
        let once = parse("H { var > 10 }").expect("parse formula");
        assert!(matches!(once, Pmtl::Historically(..)));
        if let Pmtl::Historically(atom, range) = once {
            assert_eq!(range, 0..=Time::MAX);
            assert!(matches!(*atom, Pmtl::Atom(_)));
            if let Pmtl::Atom(pred) = *atom {
                assert_eq!(pred, "var > 10".to_string());
            } else {
                unreachable!();
            }
        }
    }

    #[test]
    fn historically_once() {
        let historically = parse("H[0:1] P[2:3] { var > 10 }").expect("parse formula");
        assert!(matches!(historically, Pmtl::Historically(..)));
        if let Pmtl::Historically(once, range) = historically {
            assert_eq!(range, 0..=1);
            assert!(matches!(*once, Pmtl::Once(..)));
            if let Pmtl::Once(_, range) = *once {
                assert_eq!(range, 2..=3);
            }
        } else {
            unreachable!();
        }
    }

    #[test]
    fn once_historically() {
        let once = parse("P[2:3] H[:1] { var > 10 }").expect("parse formula");
        assert!(matches!(once, Pmtl::Once(..)));
        if let Pmtl::Once(historically, range) = once {
            assert_eq!(range, 2..=3);
            assert!(matches!(*historically, Pmtl::Historically(..)));
            if let Pmtl::Historically(_, range) = *historically {
                assert_eq!(range, 0..=1);
            }
        } else {
            unreachable!();
        }
    }

    #[test]
    fn since() {
        let since =
            parse("not { var > 10 } since[2:10] { other_var == 1 }").expect("parse formula");
        assert!(matches!(since, Pmtl::Since(..)));
        if let Pmtl::Since(args, range) = since {
            assert_eq!(range, 2..=10);
            let (lhs, rhs) = *args;
            assert!(matches!(lhs, Pmtl::Not(_)));
            assert!(matches!(rhs, Pmtl::Atom(_)));
        }
    }
}
