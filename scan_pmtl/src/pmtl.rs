use rangemap::RangeInclusiveSet;
use scan_core::{Oracle, Time};
use std::{hash::Hash, ops::RangeInclusive};

use crate::ctl::ValCtl;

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

impl<V> Pmtl<V>
where
    V: Clone,
{
    pub fn map<W: Clone, T: Fn(&V) -> W>(&self, f: &T) -> Pmtl<W> {
        match self {
            Pmtl::True => Pmtl::True,
            Pmtl::False => Pmtl::False,
            Pmtl::Atom(atom) => Pmtl::Atom(f(atom)),
            Pmtl::And(val_pmtls) => Pmtl::And(val_pmtls.iter().map(|pmtl| pmtl.map(f)).collect()),
            Pmtl::Or(val_pmtls) => Pmtl::Or(val_pmtls.iter().map(|pmtl| pmtl.map(f)).collect()),
            Pmtl::Not(val_pmtl) => Pmtl::Not(Box::new(val_pmtl.map(f))),
            Pmtl::Implies(val_pmtls) => {
                let lhs = val_pmtls.0.map(f);
                let rhs = val_pmtls.1.map(f);
                Pmtl::Implies(Box::new((lhs, rhs)))
            }
            Pmtl::Historically(val_pmtl, time_range) => {
                Pmtl::Historically(Box::new(val_pmtl.map(f)), time_range.clone())
            }
            Pmtl::Once(val_pmtl, time_range) => {
                Pmtl::Once(Box::new(val_pmtl.map(f)), time_range.clone())
            }
            Pmtl::Since(val_pmtls, time_range) => {
                let lhs = val_pmtls.0.map(f);
                let rhs = val_pmtls.1.map(f);
                Pmtl::Since(Box::new((lhs, rhs)), time_range.clone())
            }
        }
    }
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

    pub fn map<W: Clone, T: Fn(&V) -> W>(&self, f: &T) -> ValPmtl<W> {
        match self {
            ValPmtl::True => ValPmtl::True,
            ValPmtl::False => ValPmtl::False,
            ValPmtl::Atom(atom, b) => ValPmtl::Atom(f(atom), *b),
            ValPmtl::And(val_pmtls) => {
                ValPmtl::And(val_pmtls.iter().map(|pmtl| pmtl.map(f)).collect())
            }
            ValPmtl::Or(val_pmtls) => {
                ValPmtl::Or(val_pmtls.iter().map(|pmtl| pmtl.map(f)).collect())
            }
            ValPmtl::Not(val_pmtl) => ValPmtl::Not(Box::new(val_pmtl.map(f))),
            ValPmtl::Implies(val_pmtls) => {
                let lhs = val_pmtls.0.map(f);
                let rhs = val_pmtls.1.map(f);
                ValPmtl::Implies(Box::new((lhs, rhs)))
            }
            ValPmtl::Historically(val_pmtl, time_range, num_set) => ValPmtl::Historically(
                Box::new(val_pmtl.map(f)),
                time_range.clone(),
                num_set.clone(),
            ),
            ValPmtl::Once(val_pmtl, time_range, num_set) => ValPmtl::Once(
                Box::new(val_pmtl.map(f)),
                time_range.clone(),
                num_set.clone(),
            ),
            ValPmtl::Since(val_pmtls, time_range, num_set) => {
                let lhs = val_pmtls.0.map(f);
                let rhs = val_pmtls.1.map(f);
                ValPmtl::Since(Box::new((lhs, rhs)), time_range.clone(), num_set.clone())
            }
        }
    }

    pub fn update_state<S: Fn(&mut V) -> bool>(&mut self, state: &S, time: Time) {
        match self {
            ValPmtl::Atom(atom, b) => {
                *b = state(atom);
            }
            ValPmtl::And(subs) | ValPmtl::Or(subs) => {
                // Make sure all subformulae are updated
                subs.iter_mut().for_each(|f| f.update_state(state, time));
            }
            ValPmtl::Not(subformula) => {
                subformula.update_state(state, time);
            }
            ValPmtl::Implies(subformulae) => {
                let (lhs, rhs) = subformulae.as_mut();
                // Make sure all subformulae are updated
                lhs.update_state(state, time);
                rhs.update_state(state, time);
            }
            ValPmtl::Historically(sub, range, valuation) => {
                sub.update_state(state, time);
                if !sub.output(time) {
                    valuation.insert(
                        range.start().saturating_add(time)..=range.end().saturating_add(time),
                    );
                }
            }
            ValPmtl::Once(sub, range, valuation) => {
                sub.update_state(state, time);
                if sub.output(time) {
                    valuation.insert(
                        range.start().saturating_add(time)..=range.end().saturating_add(time),
                    );
                }
            }
            ValPmtl::Since(subformulae, range, valuation) => {
                let (lhs, rhs) = subformulae.as_mut();
                // Make sure all subformulae are updated
                lhs.update_state(state, time);
                rhs.update_state(state, time);
                if !lhs.output(time) {
                    valuation.clear();
                }
                if rhs.output(time) {
                    valuation.insert(
                        range.start().saturating_add(time)..=range.end().saturating_add(time),
                    );
                }
            }
            _ => {
                // nothing to do
            }
        }
    }

    pub fn update_time(&mut self, time: Time) {
        match self {
            ValPmtl::And(subs) | ValPmtl::Or(subs) => {
                // Make sure all subformulae are updated
                subs.iter_mut().for_each(|f| f.update_time(time));
            }
            ValPmtl::Not(subformula) => {
                subformula.update_time(time);
            }
            ValPmtl::Implies(subformulae) => {
                let (lhs, rhs) = subformulae.as_mut();
                // Make sure all subformulae are updated
                lhs.update_time(time);
                rhs.update_time(time);
            }
            ValPmtl::Historically(sub, range, valuation) => {
                sub.update_time(time);
                if !sub.output(time) {
                    valuation.insert(
                        range.start().saturating_add(time)..=range.end().saturating_add(time),
                    );
                }
            }
            ValPmtl::Once(sub, range, valuation) => {
                sub.update_time(time);
                if sub.output(time) {
                    valuation.insert(
                        range.start().saturating_add(time)..=range.end().saturating_add(time),
                    );
                }
            }
            ValPmtl::Since(subformulae, range, valuation) => {
                let (lhs, rhs) = subformulae.as_mut();
                // Make sure all subformulae are updated
                lhs.update_time(time);
                rhs.update_time(time);
                if !lhs.output(time) {
                    valuation.clear();
                }
                if rhs.output(time) {
                    valuation.insert(
                        range.start().saturating_add(time)..=range.end().saturating_add(time),
                    );
                }
            }
            _ => {
                // nothing to do
            }
        }
    }

    // Represents the knowledge that the given formula is always true, or always false, from the current moment.
    pub fn valuation(&self, time: Time) -> Option<bool> {
        match self {
            ValPmtl::True => Some(true),
            ValPmtl::False => Some(false),
            ValPmtl::Atom(_, _) => None,
            ValPmtl::And(items) => items
                .iter()
                .try_fold(true, |b, f| f.valuation(time).map(|v| b && v)),
            ValPmtl::Or(items) => items
                .iter()
                .try_fold(false, |b, f| f.valuation(time).map(|v| b || v)),
            ValPmtl::Not(f) => f.valuation(time).map(|b| !b),
            ValPmtl::Implies(subformulae) => {
                let lhs_val = subformulae.0.valuation(time);
                let rhs_val = subformulae.1.valuation(time);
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
                && matches!(subformulae.0.valuation(time), Some(true)))
            .then_some(true),
        }
    }
}

impl<V: Clone> ValPmtl<ValCtl<V>> {
    pub(crate) fn fold_branch(&mut self, closed_formula: Self, time: Time) {
        match self {
            ValPmtl::And(val_ctls) if let ValPmtl::And(closed_val_ctls) = closed_formula => {
                for (current_formula, closed_formula) in val_ctls.iter_mut().zip(closed_val_ctls) {
                    current_formula.fold_branch(closed_formula, time)
                }
            }
            ValPmtl::Or(val_ctls) if let ValPmtl::Or(closed_val_ctls) = closed_formula => {
                for (current_formula, closed_formula) in val_ctls.iter_mut().zip(closed_val_ctls) {
                    current_formula.fold_branch(closed_formula, time)
                }
            }
            ValPmtl::Not(val_ctl) if let ValPmtl::Not(closed_val_ctl) = closed_formula => {
                val_ctl.fold_branch(*closed_val_ctl, time)
            }
            ValPmtl::Implies(val_ctls)
                if let ValPmtl::Implies(closed_val_ctls) = closed_formula =>
            {
                val_ctls.0.fold_branch(closed_val_ctls.0, time);
                val_ctls.1.fold_branch(closed_val_ctls.1, time);
            }
            ValPmtl::Historically(val_ctl, _time_range, _num_set)
                if let ValPmtl::Historically(closed_val_ctl, _, _) = closed_formula =>
            {
                val_ctl.fold_branch(*closed_val_ctl, time);
            }
            ValPmtl::Once(val_ctl, _time_range, _num_set)
                if let ValPmtl::Once(closed_val_ctl, _, _) = closed_formula =>
            {
                val_ctl.fold_branch(*closed_val_ctl, time);
            }
            ValPmtl::Since(val_ctls, _time_range, _num_set)
                if let ValPmtl::Since(closed_val_ctls, _, _) = closed_formula =>
            {
                val_ctls.0.fold_branch(closed_val_ctls.0, time);
                val_ctls.1.fold_branch(closed_val_ctls.1, time);
            }
            ValPmtl::True | ValPmtl::False => {
                // nothing to do
            }
            ValPmtl::Atom(atom, _) => {
                if let ValPmtl::Atom(closed_atom, _) = closed_formula {
                    atom.fold_branch(closed_atom, time);
                }
            }
            _ => {
                unreachable!("formulae should match");
            }
        }
    }

    // Represents the knowledge that the given formula is always true, or always false, from the current moment.
    pub fn ctl_valuation(&self, time: Time) -> Option<bool> {
        match self {
            ValPmtl::True => Some(true),
            ValPmtl::False => Some(false),
            ValPmtl::Atom(val_ctl, _) => val_ctl.valuation(),
            ValPmtl::And(items) => items
                .iter()
                .try_fold(true, |b, f| f.ctl_valuation(time).map(|v| b && v)),
            ValPmtl::Or(items) => items
                .iter()
                .try_fold(false, |b, f| f.ctl_valuation(time).map(|v| b || v)),
            ValPmtl::Not(f) => f.ctl_valuation(time).map(|b| !b),
            ValPmtl::Implies(subformulae) => {
                let lhs_val = subformulae.0.ctl_valuation(time);
                let rhs_val = subformulae.1.ctl_valuation(time);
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
                && matches!(subformulae.0.ctl_valuation(time), Some(true)))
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
        self.assumes.iter().map(|f| f.valuation(self.time))
    }

    #[inline]
    fn output_guarantees(&self) -> impl Iterator<Item = Option<bool>> {
        self.guarantees.iter().map(|f| f.valuation(self.time))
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
    fn update_state(&mut self, state: &[bool]) {
        self.assumes
            .iter_mut()
            .for_each(|f| f.update_state(&|i: &mut usize| state[*i], self.time));
        self.guarantees
            .iter_mut()
            .for_each(|f| f.update_state(&|i: &mut usize| state[*i], self.time));
    }

    // From Ulus 2024: Online monitoring of metric temporal logic using sequential networks. Link: <http://arxiv.org/abs/1901.00175v2>
    fn update_time(&mut self, time: Time) {
        assert!(self.time <= time);
        self.assumes.iter_mut().for_each(|f| f.update_time(time));
        self.guarantees.iter_mut().for_each(|f| f.update_time(time));
        self.time = time;
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn since_1() {
        let formula = Pmtl::Since(Box::new((Pmtl::Atom(0), Pmtl::Atom(1))), 0..=Time::MAX);
        let mut oracle = PmtlOracle::new(&[], &[formula]);
        oracle.update_state(&[false, true]);
        assert!(oracle.final_output_guarantees().any(|b| b));
        oracle.update_state(&[false, true]);
        assert!(oracle.final_output_guarantees().any(|b| b));
        oracle.update_time(1);
        assert!(oracle.final_output_guarantees().any(|b| b));
        oracle.update_state(&[true, true]);
        assert!(oracle.final_output_guarantees().any(|b| b));
        oracle.update_time(2);
        assert!(oracle.final_output_guarantees().any(|b| b));
        oracle.update_state(&[true, true]);
        assert!(oracle.final_output_guarantees().any(|b| b));
        oracle.update_time(3);
        assert!(oracle.final_output_guarantees().any(|b| b));
        oracle.update_state(&[true, false]);
        assert!(oracle.final_output_guarantees().any(|b| b));
        oracle.update_time(4);
        assert!(oracle.final_output_guarantees().any(|b| b));
        oracle.update_state(&[false, false]);
        assert!(oracle.final_output_guarantees().any(|b| !b));
    }

    #[test]
    fn since_2() {
        let formula = Pmtl::Since(Box::new((Pmtl::Atom(0), Pmtl::Atom(1))), 0..=2);
        let mut oracle = PmtlOracle::new(&[], &[formula]);
        oracle.update_state(&[false, true]);
        assert!(oracle.final_output_guarantees().any(|b| b));
        oracle.update_state(&[false, true]);
        assert!(oracle.final_output_guarantees().any(|b| b));
        oracle.update_time(1);
        assert!(oracle.final_output_guarantees().any(|b| b));
        oracle.update_state(&[true, true]);
        assert!(oracle.final_output_guarantees().any(|b| b));
        oracle.update_time(2);
        assert!(oracle.final_output_guarantees().any(|b| b));
        oracle.update_state(&[true, false]);
        assert!(oracle.final_output_guarantees().any(|b| b));
        oracle.update_time(3);
        assert!(oracle.final_output_guarantees().any(|b| b));
        oracle.update_state(&[true, false]);
        assert!(oracle.final_output_guarantees().any(|b| b));
        oracle.update_time(4);
        assert!(oracle.final_output_guarantees().any(|b| b));
        oracle.update_state(&[true, false]);
        assert!(oracle.final_output_guarantees().any(|b| b));
        oracle.update_time(5);
        assert!(oracle.final_output_guarantees().any(|b| !b));
    }

    #[test]
    fn since_3() {
        let formula = Pmtl::Since(Box::new((Pmtl::Atom(0), Pmtl::Atom(1))), 1..=2);
        let mut oracle = PmtlOracle::new(&[], &[formula]);
        oracle.update_state(&[false, true]);
        assert!(oracle.final_output_guarantees().any(|b| !b));
        oracle.update_state(&[false, true]);
        assert!(oracle.final_output_guarantees().any(|b| !b));
        oracle.update_time(1);
        assert!(oracle.final_output_guarantees().any(|b| !b));
        oracle.update_state(&[true, true]);
        assert!(oracle.final_output_guarantees().any(|b| !b));
        oracle.update_time(2);
        assert!(oracle.final_output_guarantees().any(|b| b));
        oracle.update_state(&[true, false]);
        assert!(oracle.final_output_guarantees().any(|b| b));
        oracle.update_time(3);
        assert!(oracle.final_output_guarantees().any(|b| b));
        oracle.update_state(&[true, false]);
        assert!(oracle.final_output_guarantees().any(|b| b));
        oracle.update_time(4);
        assert!(oracle.final_output_guarantees().any(|b| b));
        oracle.update_state(&[true, false]);
        assert!(oracle.final_output_guarantees().any(|b| b));
        oracle.update_time(5);
        assert!(oracle.final_output_guarantees().any(|b| !b));
    }

    //     #[test]
    //     fn since_4() {
    //         let formula = Pmtl::Since(Box::new((Pmtl::Atom(0), Pmtl::Atom(1))), 1, 2);
    //         let oracle = PmtlOracle::new(&[], &[formula]);
    //         let mut state = oracle.generate();
    //         state.update(&[false, true], 0);
    //         assert!(state.final_output_guarantees().any(|b| !b));
    //         state.update(&[false, true], 1);
    //         assert!(state.final_output_guarantees().any(|b| !b));
    //         state.update(&[false, true], 2);
    //         assert!(state.final_output_guarantees().any(|b| !b));
    //         state.update(&[true, true], 2);
    //         assert!(state.final_output_guarantees().any(|b| !b));
    //         state.update(&[true, false], 3);
    //         assert!(state.final_output_guarantees().any(|b| b));
    //         state.update(&[true, false], 4);
    //         assert!(state.final_output_guarantees().any(|b| b));
    //         state.update(&[true, false], 5);
    //         assert!(state.final_output_guarantees().any(|b| !b));
    //     }

    #[test]
    fn historically_once() {
        let formula = Pmtl::Historically(
            Box::new(Pmtl::Once(Box::new(Pmtl::Atom(0)), 0..=Time::MAX)),
            0..=Time::MAX,
        );
        let mut oracle = PmtlOracle::new(&[], &[formula]);
        oracle.update_state(&[false]);
        assert!(oracle.output_guarantees().all(|b| b.is_some_and(|b| !b)));
        oracle.update_state(&[true]);
        assert!(oracle.output_guarantees().all(|b| b.is_some_and(|b| !b)));
    }

    //     #[test]
    //     fn previously() {
    //         let formula = Pmtl::Once(Box::new(Pmtl::Atom(0)), 1, 2);
    //         let oracle = PmtlOracle::new(&[], &[formula]);
    //         let mut state = oracle.generate();
    //         state.update(&[false], 0);
    //         assert!(state.final_output_guarantees().any(|b| !b));
    //         state.update(&[false], 0);
    //         assert!(state.final_output_guarantees().any(|b| !b));
    //         state.update(&[true], 1);
    //         assert!(state.final_output_guarantees().any(|b| !b));
    //         state.update(&[false], 2);
    //         assert!(state.final_output_guarantees().any(|b| b));
    //         state.update(&[false], 3);
    //         assert!(state.final_output_guarantees().any(|b| b));
    //         state.update(&[false], 3);
    //         assert!(state.final_output_guarantees().any(|b| b));
    //         state.update(&[true], 4);
    //         assert!(state.final_output_guarantees().any(|b| !b));
    //     }
}
