use rangemap::RangeInclusiveSet;
use scan_core::{Oracle, Time};
use std::{hash::Hash, ops::RangeInclusive};

/// A Past-time Metric Temporal Logic (PMTL) formula.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum Pmtl<V>
where
    V: Clone,
{
    /// The true formula.
    True,
    /// The false formula.
    False,
    /// An atomic formula.
    Atom(V),
    /// Logical disjunction of a list of formulae.
    And(Box<[Pmtl<V>]>),
    /// Logical conjunction of a list of formulae.
    Or(Box<[Pmtl<V>]>),
    /// Logical negation of a formula.
    Not(Box<Pmtl<V>>),
    /// Logical implication of a antecedent formula and a consequent formula.
    Implies(Box<(Pmtl<V>, Pmtl<V>)>),
    /// Temporal historical predicate over a formula (with bounds).
    Historically(Box<Pmtl<V>>, RangeInclusive<Time>),
    /// Temporal previously predicate over a formula (with bounds).
    Once(Box<Pmtl<V>>, RangeInclusive<Time>),
    /// Temporal since predicate over a formula (with bounds).
    Since(Box<(Pmtl<V>, Pmtl<V>)>, RangeInclusive<Time>),
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) enum ValPmtl<V>
where
    V: Clone,
{
    True,
    False,
    Atom(V, bool),
    And(Box<[ValPmtl<V>]>),
    Or(Box<[ValPmtl<V>]>),
    Not(Box<ValPmtl<V>>),
    Implies(Box<(ValPmtl<V>, ValPmtl<V>)>),
    Historically(
        Box<ValPmtl<V>>,
        RangeInclusive<Time>,
        RangeInclusiveSet<Time>,
    ),
    Once(
        Box<ValPmtl<V>>,
        RangeInclusive<Time>,
        RangeInclusiveSet<Time>,
    ),
    Since(
        Box<(ValPmtl<V>, ValPmtl<V>)>,
        RangeInclusive<Time>,
        RangeInclusiveSet<Time>,
    ),
}

impl<V> From<&Pmtl<V>> for ValPmtl<V>
where
    V: Clone,
{
    fn from(value: &Pmtl<V>) -> Self {
        match value {
            Pmtl::True => ValPmtl::True,
            Pmtl::False => ValPmtl::False,
            Pmtl::Atom(a) => ValPmtl::Atom(a.clone(), false),
            Pmtl::And(pmtls) => ValPmtl::And(pmtls.iter().map(|f| f.into()).collect()),
            Pmtl::Or(pmtls) => ValPmtl::Or(pmtls.iter().map(|f| f.into()).collect()),
            Pmtl::Not(pmtl) => ValPmtl::Not(Box::new(pmtl.as_ref().into())),
            Pmtl::Implies(pmtls) => {
                ValPmtl::Implies(Box::new(((&pmtls.0).into(), (&pmtls.1).into())))
            }
            Pmtl::Historically(pmtl, range) => ValPmtl::Historically(
                Box::new(pmtl.as_ref().into()),
                range.clone(),
                RangeInclusiveSet::new(),
            ),
            Pmtl::Once(pmtl, range) => ValPmtl::Once(
                Box::new(pmtl.as_ref().into()),
                range.clone(),
                RangeInclusiveSet::new(),
            ),
            Pmtl::Since(pmtls, range) => ValPmtl::Since(
                Box::new(((&pmtls.0).into(), (&pmtls.1).into())),
                range.clone(),
                RangeInclusiveSet::new(),
            ),
        }
    }
}

impl<V: Clone> ValPmtl<V> {
    // From Ulus 2024: Online monitoring of metric temporal logic using sequential networks. Link: <http://arxiv.org/abs/1901.00175v2>
    pub fn output(&self, time: Time) -> bool {
        match self {
            ValPmtl::True => true,
            ValPmtl::False => false,
            ValPmtl::Atom(_atom, b) => *b,
            ValPmtl::And(subs) => subs.iter().all(|f| f.output(time)),
            ValPmtl::Or(subs) => subs.iter().any(|f| f.output(time)),
            ValPmtl::Not(subformula) => !subformula.output(time),
            ValPmtl::Implies(subformulae) => {
                let (lhs, rhs) = subformulae.as_ref();
                rhs.output(time) || !lhs.output(time)
            }
            ValPmtl::Historically(_sub, _range, valuation) => !valuation.contains(&time),
            ValPmtl::Once(_sub, _range, valuation) => valuation.contains(&time),
            ValPmtl::Since(_subformulae, _range, valuation) => valuation.contains(&time),
        }
    }

    pub fn update<S: Fn(&mut V) -> bool>(&mut self, state: &S, time: Time) {
        match self {
            ValPmtl::Atom(atom, b) => {
                *b = state(atom);
            }
            ValPmtl::And(subs) | ValPmtl::Or(subs) => {
                // Make sure all subformulae are updated
                subs.iter_mut().for_each(|f| f.update(state, time));
            }
            ValPmtl::Not(subformula) => {
                subformula.update(state, time);
            }
            ValPmtl::Implies(subformulae) => {
                let (lhs, rhs) = subformulae.as_mut();
                // Make sure all subformulae are updated
                lhs.update(state, time);
                rhs.update(state, time);
            }
            ValPmtl::Historically(sub, range, valuation) => {
                sub.update(state, time);
                if !sub.output(time) {
                    valuation.insert(
                        range.start().saturating_add(time)..=range.end().saturating_add(time),
                    );
                }
            }
            ValPmtl::Once(sub, range, valuation) => {
                sub.update(state, time);
                if sub.output(time) {
                    valuation.insert(
                        range.start().saturating_add(time)..=range.end().saturating_add(time),
                    );
                }
            }
            ValPmtl::Since(subformulae, range, valuation) => {
                let (lhs, rhs) = subformulae.as_mut();
                // Make sure all subformulae are updated
                lhs.update(state, time);
                rhs.update(state, time);
                if !lhs.output(time) {
                    valuation.clear();
                }
                if rhs.output(time) {
                    valuation.insert(
                        range.start().saturating_add(time)..=range.end().saturating_add(time),
                    );
                }
            }
            ValPmtl::True | ValPmtl::False => {
                // nothing to do
            }
        }
    }

    // Represents the knowledge that the given formula is always true, or always false, from the current moment.
    pub fn valuation<Val: Fn(&V) -> Option<bool>>(&self, time: Time, val: &Val) -> Option<bool> {
        match self {
            ValPmtl::True => Some(true),
            ValPmtl::False => Some(false),
            ValPmtl::Atom(atom, _) => val(atom),
            ValPmtl::And(items) => items
                .iter()
                .try_fold(true, |b, f| f.valuation(time, val).map(|v| b && v)),
            ValPmtl::Or(items) => items
                .iter()
                .try_fold(false, |b, f| f.valuation(time, val).map(|v| b || v)),
            ValPmtl::Not(f) => f.valuation(time, val).map(|b| !b),
            ValPmtl::Implies(subformulae) => {
                let lhs_val = subformulae.0.valuation(time, val);
                let rhs_val = subformulae.1.valuation(time, val);
                if rhs_val.is_some_and(|b| b) || lhs_val.is_some_and(|b| !b) {
                    Some(true)
                } else if rhs_val.is_some_and(|b| !b) && lhs_val.is_some_and(|b| b) {
                    Some(false)
                } else {
                    None
                }
            }
            // Valuation set of Historically represents the set of time moments in which we know the formula to be false.
            ValPmtl::Historically(_subformula, _range, valuation) => valuation
                .last()
                .is_some_and(|range| *range.start() <= time && *range.end() == Time::MAX)
                .then_some(false),
            // Valuation set of Previously represents the set of time moments in which we know the formula to be true.
            ValPmtl::Once(_subformula, _range, valuation) => valuation
                .last()
                .is_some_and(|range| *range.start() <= time && *range.end() == Time::MAX)
                .then_some(true),
            // Valuation set of Since represents the set of time moments in which we know the formula to be true if its lhs argument is true from then on.
            ValPmtl::Since(subformulae, _range, valuation) => (valuation
                .last()
                .is_some_and(|range| *range.start() <= time && *range.end() == Time::MAX)
                && matches!(subformulae.0.valuation(time, val), Some(true)))
            .then_some(true),
        }
    }
}

/// An oracle for PMTL properties over timed, dense traces.
#[derive(Debug, Clone)]
pub struct PmtlOracle {
    assumes: Vec<ValPmtl<usize>>,
    guarantees: Vec<ValPmtl<usize>>,
    time: Time,
}

impl PmtlOracle {
    /// Creates an oracle from assumes and guarantees PMTL formulae.
    pub fn new(assumes: &[Pmtl<usize>], guarantees: &[Pmtl<usize>]) -> Self {
        Self {
            assumes: assumes.iter().map(|f| f.into()).collect(),
            guarantees: guarantees.iter().map(|f| f.into()).collect(),
            time: 0,
        }
    }
}

impl Oracle for PmtlOracle {
    #[inline]
    fn output_assumes(&self) -> impl Iterator<Item = Option<bool>> {
        self.assumes
            .iter()
            .map(|f| f.valuation(self.time, &|_| None))
    }

    #[inline]
    fn output_guarantees(&self) -> impl Iterator<Item = Option<bool>> {
        self.guarantees
            .iter()
            .map(|f| f.valuation(self.time, &|_| None))
    }

    #[inline]
    fn final_output_assumes(&self) -> impl Iterator<Item = bool> {
        self.assumes.iter().map(|f| f.output(self.time))
    }

    #[inline]
    fn final_output_guarantees(&self) -> impl Iterator<Item = bool> {
        self.guarantees.iter().map(|f| f.output(self.time))
    }

    // From Ulus 2024: Online monitoring of metric temporal logic using sequential networks. Link: <http://arxiv.org/abs/1901.00175v2>
    fn update(&mut self, state: &[bool], time: Time) {
        assert!(self.time <= time);
        self.time = time;
        self.assumes
            .iter_mut()
            .for_each(|f| f.update(&|i: &mut usize| state[*i], self.time));
        self.guarantees
            .iter_mut()
            .for_each(|f| f.update(&|i: &mut usize| state[*i], self.time));
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn since_1() {
        let formula = Pmtl::Since(Box::new((Pmtl::Atom(0), Pmtl::Atom(1))), 0..=Time::MAX);
        let mut oracle = PmtlOracle::new(&[], &[formula]);
        oracle.update(&[false, true], 0);
        assert!(oracle.final_output_guarantees().any(|b| b));
        oracle.update(&[false, true], 0);
        assert!(oracle.final_output_guarantees().any(|b| b));
        oracle.update(&[false, true], 1);
        assert!(oracle.final_output_guarantees().any(|b| b));
        oracle.update(&[true, true], 1);
        assert!(oracle.final_output_guarantees().any(|b| b));
        oracle.update(&[true, true], 2);
        assert!(oracle.final_output_guarantees().any(|b| b));
        oracle.update(&[true, true], 2);
        assert!(oracle.final_output_guarantees().any(|b| b));
        oracle.update(&[true, true], 3);
        assert!(oracle.final_output_guarantees().any(|b| b));
        oracle.update(&[true, false], 3);
        assert!(oracle.final_output_guarantees().any(|b| b));
        oracle.update(&[true, false], 4);
        assert!(oracle.final_output_guarantees().any(|b| b));
        oracle.update(&[false, false], 4);
        assert!(oracle.final_output_guarantees().any(|b| !b));
    }

    #[test]
    fn since_2() {
        let formula = Pmtl::Since(Box::new((Pmtl::Atom(0), Pmtl::Atom(1))), 0..=2);
        let mut oracle = PmtlOracle::new(&[], &[formula]);
        oracle.update(&[false, true], 0);
        assert!(oracle.final_output_guarantees().any(|b| b));
        oracle.update(&[false, true], 0);
        assert!(oracle.final_output_guarantees().any(|b| b));
        oracle.update(&[false, true], 1);
        assert!(oracle.final_output_guarantees().any(|b| b));
        oracle.update(&[true, true], 1);
        assert!(oracle.final_output_guarantees().any(|b| b));
        oracle.update(&[true, true], 2);
        assert!(oracle.final_output_guarantees().any(|b| b));
        oracle.update(&[true, false], 2);
        assert!(oracle.final_output_guarantees().any(|b| b));
        oracle.update(&[true, false], 3);
        assert!(oracle.final_output_guarantees().any(|b| b));
        oracle.update(&[true, false], 3);
        assert!(oracle.final_output_guarantees().any(|b| b));
        oracle.update(&[true, false], 4);
        assert!(oracle.final_output_guarantees().any(|b| b));
        oracle.update(&[true, false], 4);
        assert!(oracle.final_output_guarantees().any(|b| b));
        oracle.update(&[true, false], 5);
        assert!(oracle.final_output_guarantees().any(|b| !b));
    }

    #[test]
    fn since_3() {
        let formula = Pmtl::Since(Box::new((Pmtl::Atom(0), Pmtl::Atom(1))), 1..=2);
        let mut oracle = PmtlOracle::new(&[], &[formula]);
        oracle.update(&[false, true], 0);
        assert!(oracle.final_output_guarantees().any(|b| !b));
        oracle.update(&[false, true], 0);
        assert!(oracle.final_output_guarantees().any(|b| !b));
        oracle.update(&[false, true], 1);
        assert!(oracle.final_output_guarantees().any(|b| !b));
        oracle.update(&[true, true], 1);
        assert!(oracle.final_output_guarantees().any(|b| !b));
        oracle.update(&[true, true], 2);
        assert!(oracle.final_output_guarantees().any(|b| b));
        oracle.update(&[true, false], 2);
        assert!(oracle.final_output_guarantees().any(|b| b));
        oracle.update(&[true, false], 3);
        assert!(oracle.final_output_guarantees().any(|b| b));
        oracle.update(&[true, false], 3);
        assert!(oracle.final_output_guarantees().any(|b| b));
        oracle.update(&[true, false], 4);
        assert!(oracle.final_output_guarantees().any(|b| b));
        oracle.update(&[true, false], 4);
        assert!(oracle.final_output_guarantees().any(|b| b));
        oracle.update(&[true, false], 5);
        assert!(oracle.final_output_guarantees().any(|b| !b));
    }

    //     #[test]
    //     fn since_4() {
    //         let formula = Pmtl::Since(Box::new((Pmtl::Atom(0), Pmtl::Atom(1))), 1, 2);
    //         let oracle = PmtlOracle::new(&[], &[formula]);
    //         let mut state = oracle.generate();
    //         state.update(&[false, true], 0, 0);
    //         assert!(state.final_output_guarantees().any(|b| !b));
    //         state.update(&[false, true], 1, 0);
    //         assert!(state.final_output_guarantees().any(|b| !b));
    //         state.update(&[false, true], 2, 0);
    //         assert!(state.final_output_guarantees().any(|b| !b));
    //         state.update(&[true, true], 2, 0);
    //         assert!(state.final_output_guarantees().any(|b| !b));
    //         state.update(&[true, false], 3, 0);
    //         assert!(state.final_output_guarantees().any(|b| b));
    //         state.update(&[true, false], 4, 0);
    //         assert!(state.final_output_guarantees().any(|b| b));
    //         state.update(&[true, false], 5, 0);
    //         assert!(state.final_output_guarantees().any(|b| !b));
    //     }

    #[test]
    fn historically_once() {
        let formula = Pmtl::Historically(
            Box::new(Pmtl::Once(Box::new(Pmtl::Atom(0)), 0..=Time::MAX)),
            0..=Time::MAX,
        );
        let mut oracle = PmtlOracle::new(&[], &[formula]);
        oracle.update(&[false], 0);
        assert!(oracle.output_guarantees().all(|b| b.is_some_and(|b| !b)));
        oracle.update(&[true], 0);
        assert!(oracle.output_guarantees().all(|b| b.is_some_and(|b| !b)));
    }

    //     #[test]
    //     fn previously() {
    //         let formula = Pmtl::Once(Box::new(Pmtl::Atom(0)), 1, 2);
    //         let oracle = PmtlOracle::new(&[], &[formula]);
    //         let mut state = oracle.generate();
    //         state.update(&[false], 0, 0);
    //         assert!(state.final_output_guarantees().any(|b| !b));
    //         state.update(&[false], 0, 0);
    //         assert!(state.final_output_guarantees().any(|b| !b));
    //         state.update(&[true], 1, 0);
    //         assert!(state.final_output_guarantees().any(|b| !b));
    //         state.update(&[false], 2, 0);
    //         assert!(state.final_output_guarantees().any(|b| b));
    //         state.update(&[false], 3, 0);
    //         assert!(state.final_output_guarantees().any(|b| b));
    //         state.update(&[false], 3, 0);
    //         assert!(state.final_output_guarantees().any(|b| b));
    //         state.update(&[true], 4, 0);
    //         assert!(state.final_output_guarantees().any(|b| !b));
    //     }
}
