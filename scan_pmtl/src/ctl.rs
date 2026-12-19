use scan_core::{Oracle, OracleTree, Time};

use crate::Pmtl;
use crate::pmtl::ValPmtl;

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum Ctl<V>
where
    V: Clone,
{
    All(Box<Pmtl<Ctl<V>>>),
    Exist(Box<Pmtl<Ctl<V>>>),
    Atom(V),
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) enum ValCtl<V>
where
    V: Clone,
{
    All(Box<ValPmtl<ValCtl<V>>>, Option<bool>, bool),
    Exist(Box<ValPmtl<ValCtl<V>>>, Option<bool>, bool),
    Atom(V, bool),
}

impl<V: Clone + 'static> From<&Ctl<V>> for ValCtl<V> {
    fn from(value: &Ctl<V>) -> Self {
        match value {
            Ctl::Atom(a) => ValCtl::Atom(a.clone(), false),
            Ctl::Exist(path_ctl) => {
                let valpmtl_ctl: ValPmtl<Ctl<V>> = path_ctl.as_ref().into();
                let valpmtl_valctl = valpmtl_ctl.map(&|ctl| ValCtl::from(ctl));
                ValCtl::Exist(Box::new(valpmtl_valctl), None, false)
            }
            Ctl::All(path_ctl) => {
                let valpmtl_ctl: ValPmtl<Ctl<V>> = path_ctl.as_ref().into();
                let valpmtl_valctl = valpmtl_ctl.map(&|ctl| ValCtl::from(ctl));
                ValCtl::All(Box::new(valpmtl_valctl), None, false)
            }
        }
    }
}

impl<V: Clone> ValCtl<V> {
    // From Ulus 2024: Online monitoring of metric temporal logic using sequential networks. Link: <http://arxiv.org/abs/1901.00175v2>
    pub fn output(&self, time: Time) -> bool {
        match self {
            ValCtl::Atom(_atom, b) => *b,
            ValCtl::Exist(_val_pmtl, val, true) => val.unwrap_or(false),
            ValCtl::All(_val_pmtl, val, true) => val.unwrap_or(true),
            ValCtl::Exist(val_pmtl, _val, false) | ValCtl::All(val_pmtl, _val, false) => {
                val_pmtl.output(time)
            }
        }
    }

    pub fn update<S: Fn(&mut V) -> bool>(&mut self, state: &S, time: Time) {
        match self {
            ValCtl::Atom(atom, b) => {
                *b = state(atom);
            }
            ValCtl::Exist(val_pmtl, val, folded) => {
                val_pmtl.update(
                    &|ctl| {
                        ctl.update(state, time);
                        ctl.output(time)
                    },
                    time,
                );
                *val = val_pmtl.valuation(time, &|ctl| ctl.valuation());
                *folded = false;
            }
            ValCtl::All(val_pmtl, val, folded) => {
                val_pmtl.update(
                    &|ctl| {
                        ctl.update(state, time);
                        ctl.output(time)
                    },
                    time,
                );
                *val = val_pmtl.valuation(time, &|ctl| ctl.valuation());
                *folded = false;
            }
        }
    }

    pub fn valuation(&self) -> Option<bool> {
        match self {
            ValCtl::Atom(_, _) => None,
            ValCtl::Exist(_val_path_ctl, val, _) => *val,
            ValCtl::All(_val_path_ctl, val, _) => *val,
        }
    }

    pub fn fold_branch(&mut self, closed_formula: Self, time: Time) {
        match self {
            ValCtl::Exist(val_pmtl, val, folded)
                if let ValCtl::Exist(closed_val_pmtl, closed_val, closed_folded) =
                    closed_formula =>
            {
                let closed_out = if closed_folded {
                    closed_val.unwrap_or(false)
                } else {
                    closed_val_pmtl.output(time)
                };
                val_pmtl.fold_branch(*closed_val_pmtl, time);
                let new_val = val_pmtl.valuation(time, &|ctl| ctl.valuation());
                if new_val.is_some() {
                    assert!(val.is_none_or(|b| b == new_val.unwrap()));
                    *val = new_val;
                } else {
                    assert!(val.is_none());
                }
                *folded = true;
                if closed_out {
                    assert!(val.is_none_or(|b| b));
                    *val = Some(true);
                }
            }
            ValCtl::All(val_pmtl, val, folded)
                if let ValCtl::All(closed_val_pmtl, closed_val, closed_folded) = closed_formula =>
            {
                let closed_out = if closed_folded {
                    closed_val.unwrap_or(true)
                } else {
                    closed_val_pmtl.output(time)
                };
                val_pmtl.fold_branch(*closed_val_pmtl, time);
                let new_val = val_pmtl.valuation(time, &|ctl| ctl.valuation());
                if new_val.is_some() {
                    assert!(val.is_none_or(|b| b == new_val.unwrap()));
                    *val = new_val;
                } else {
                    assert!(val.is_none());
                }
                *folded = true;
                if !closed_out {
                    assert!(val.is_none_or(|b| !b));
                    *val = Some(false);
                }
            }
            ValCtl::Atom(_, _) => {
                // nothing to do
            }
            _ => {
                unreachable!("formulae should match");
            }
        }
    }
}

/// An oracle for PCTL properties over timed, dense traces.
#[derive(Debug, Clone)]
pub struct CtlOracle {
    assumes: Box<[ValCtl<usize>]>,
    guarantees: Box<[ValCtl<usize>]>,
    time: Time,
    folding: bool,
}

impl CtlOracle {
    /// Creates an oracle from assumes and guarantees CMTL formulae.
    pub fn new(assumes: &[Ctl<usize>], guarantees: &[Ctl<usize>]) -> Self {
        Self {
            assumes: assumes.iter().map(|f| f.into()).collect(),
            guarantees: guarantees.iter().map(|f| f.into()).collect(),
            time: 0,
            folding: false,
        }
    }
}

impl OracleTree for CtlOracle {
    fn fold_branch(&mut self, closed: Self) {
        self.folding = true;
        for (current_formula, closed_formula) in self.assumes.iter_mut().zip(closed.assumes) {
            current_formula.fold_branch(closed_formula, self.time);
        }
        for (current_formula, closed_formula) in self.guarantees.iter_mut().zip(closed.guarantees) {
            current_formula.fold_branch(closed_formula, self.time);
        }
    }
}

impl Oracle for CtlOracle {
    #[inline]
    fn output_assumes(&self) -> impl Iterator<Item = Option<bool>> {
        self.assumes.iter().map(move |f| f.valuation())
    }

    #[inline]
    fn output_guarantees(&self) -> impl Iterator<Item = Option<bool>> {
        self.guarantees.iter().map(move |f| f.valuation())
    }

    #[inline]
    fn final_output_assumes(&self) -> impl Iterator<Item = bool> {
        // assert!(self.folding);
        self.assumes.iter().map(move |f| f.output(self.time))
    }

    #[inline]
    fn final_output_guarantees(&self) -> impl Iterator<Item = bool> {
        // assert!(self.folding);
        self.guarantees.iter().map(move |f| f.output(self.time))
    }

    // From Ulus 2024: Online monitoring of metric temporal logic using sequential networks. Link: <http://arxiv.org/abs/1901.00175v2>
    fn update(&mut self, state: &[bool], time: Time) {
        assert!(self.time <= time);
        self.time = time;
        self.folding = false;
        for f in self.assumes.iter_mut() {
            f.update(&|i: &mut usize| *state.get(*i).unwrap(), self.time)
        }
        for f in self.guarantees.iter_mut() {
            f.update(&|i: &mut usize| *state.get(*i).unwrap(), self.time)
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn all_historically() {
        let ctl = Ctl::All(Box::new(Pmtl::Historically(
            Box::new(Pmtl::Atom(Ctl::Atom(0))),
            0..=Time::MAX,
        )));
        let mut oracle = CtlOracle::new(&[], &[ctl]);
        // assert_eq!(oracle.output_guarantees().next().unwrap(), None);
        // assert!(oracle.final_output_guarantees().next().unwrap());
        oracle.update(&[true], 0);
        assert_eq!(oracle.output_guarantees().next().unwrap(), None);
        // assert!(oracle.final_output_guarantees().next().unwrap());
        let node = oracle.clone();
        let mut branch = node.clone();
        branch.update(&[true], 0);
        assert_eq!(branch.output_guarantees().next().unwrap(), None);
        // assert!(branch.final_output_guarantees().next().unwrap());
        oracle.fold_branch(branch);
        assert_eq!(oracle.output_guarantees().next().unwrap(), None);
        assert!(oracle.final_output_guarantees().next().unwrap());
        let mut branch = node.clone();
        branch.update(&[false], 0);
        assert_eq!(branch.output_guarantees().next().unwrap(), Some(false));
        // Still true because All predicates over 0 branches
        // because branch has not been folded yet
        // assert!(branch.final_output_guarantees().next().unwrap());
        oracle.fold_branch(branch);
        assert_eq!(oracle.output_guarantees().next().unwrap(), Some(false));
        assert!(!oracle.final_output_guarantees().next().unwrap());
        let mut branch = node.clone();
        branch.update(&[true], 0);
        assert_eq!(branch.output_guarantees().next().unwrap(), None);
        // assert!(branch.final_output_guarantees().next().unwrap());
        oracle.fold_branch(branch);
        assert_eq!(oracle.output_guarantees().next().unwrap(), Some(false));
        assert!(!oracle.final_output_guarantees().next().unwrap());
        let mut branch = node.clone();
        branch.update(&[true], 0);
        assert_eq!(branch.output_guarantees().next().unwrap(), None);
        // assert!(branch.final_output_guarantees().next().unwrap());
        oracle.fold_branch(branch);
        assert_eq!(oracle.output_guarantees().next().unwrap(), Some(false));
        assert!(!oracle.final_output_guarantees().next().unwrap());
    }

    #[test]
    fn exist_once() {
        let ctl = Ctl::Exist(Box::new(Pmtl::Once(
            Box::new(Pmtl::Atom(Ctl::Atom(0))),
            0..=Time::MAX,
        )));
        let mut oracle = CtlOracle::new(&[], &[ctl]);
        // assert_eq!(oracle.output_guarantees().next().unwrap(), None);
        // assert!(!oracle.final_output_guarantees().next().unwrap());
        oracle.update(&[false], 0);
        assert_eq!(oracle.output_guarantees().next().unwrap(), None);
        // assert!(!oracle.final_output_guarantees().next().unwrap());
        let node = oracle.clone();
        let mut branch = node.clone();
        branch.update(&[false], 0);
        assert_eq!(branch.output_guarantees().next().unwrap(), None);
        // assert!(branch.final_output_guarantees().next().unwrap());
        oracle.fold_branch(branch);
        assert_eq!(oracle.output_guarantees().next().unwrap(), None);
        assert!(!oracle.final_output_guarantees().next().unwrap());
        let mut branch = node.clone();
        branch.update(&[true], 0);
        assert_eq!(branch.output_guarantees().next().unwrap(), Some(true));
        // Still true because All predicates over 0 branches
        // assert!(branch.final_output_guarantees().next().unwrap());
        oracle.fold_branch(branch);
        assert_eq!(oracle.output_guarantees().next().unwrap(), Some(true));
        assert!(oracle.final_output_guarantees().next().unwrap());
        let mut branch = node.clone();
        branch.update(&[false], 0);
        assert_eq!(branch.output_guarantees().next().unwrap(), None);
        // assert!(branch.final_output_guarantees().next().unwrap());
        oracle.fold_branch(branch);
        assert_eq!(oracle.output_guarantees().next().unwrap(), Some(true));
        assert!(oracle.final_output_guarantees().next().unwrap());
    }

    #[test]
    fn exist_not_historically_not() {
        let ctl = Ctl::Exist(Box::new(Pmtl::Not(Box::new(Pmtl::Historically(
            Box::new(Pmtl::Not(Box::new(Pmtl::Atom(Ctl::Atom(0))))),
            0..=Time::MAX,
        )))));
        let mut oracle = CtlOracle::new(&[], &[ctl]);
        // assert_eq!(oracle.output_guarantees().next().unwrap(), None);
        // assert!(!oracle.final_output_guarantees().next().unwrap());
        oracle.update(&[false], 0);
        assert_eq!(oracle.output_guarantees().next().unwrap(), None);
        // assert!(!oracle.final_output_guarantees().next().unwrap());
        let node = oracle.clone();
        let mut branch = node.clone();
        branch.update(&[false], 0);
        assert_eq!(branch.output_guarantees().next().unwrap(), None);
        // assert!(branch.final_output_guarantees().next().unwrap());
        oracle.fold_branch(branch);
        assert_eq!(oracle.output_guarantees().next().unwrap(), None);
        assert!(!oracle.final_output_guarantees().next().unwrap());
        let mut branch = node.clone();
        branch.update(&[true], 0);
        assert_eq!(branch.output_guarantees().next().unwrap(), Some(true));
        // Still true because All predicates over 0 branches
        // assert!(branch.final_output_guarantees().next().unwrap());
        oracle.fold_branch(branch);
        assert_eq!(oracle.output_guarantees().next().unwrap(), Some(true));
        assert!(oracle.final_output_guarantees().next().unwrap());
        let mut branch = node.clone();
        branch.update(&[false], 0);
        assert_eq!(branch.output_guarantees().next().unwrap(), None);
        // assert!(branch.final_output_guarantees().next().unwrap());
        oracle.fold_branch(branch);
        assert_eq!(oracle.output_guarantees().next().unwrap(), Some(true));
        assert!(oracle.final_output_guarantees().next().unwrap());
    }

    #[test]
    fn not_all_historically_not() {
        let always_false = Ctl::All(Box::new(Pmtl::Historically(
            Box::new(Pmtl::Not(Box::new(Pmtl::Atom(Ctl::Atom(0))))),
            0..=Time::MAX,
        )));
        let not_always_false = Ctl::All(Box::new(Pmtl::Not(Box::new(Pmtl::Atom(
            always_false.clone(),
        )))));
        let mut oracle = CtlOracle::new(&[], &[always_false, not_always_false]);
        // assert_eq!(oracle.output_guarantees().next().unwrap(), None);
        // assert!(!oracle.final_output_guarantees().next().unwrap());
        oracle.update(&[false], 0);
        assert_eq!(
            oracle.output_guarantees().collect::<Vec<_>>(),
            vec![None, None]
        );
        assert_eq!(
            oracle.final_output_guarantees().collect::<Vec<_>>(),
            vec![true, false]
        );
        // assert!(!oracle.final_output_guarantees().next().unwrap());
        let node = oracle.clone();
        let mut branch = node.clone();
        branch.update(&[false], 0);
        assert_eq!(
            branch.output_guarantees().collect::<Vec<_>>(),
            vec![None, None]
        );
        assert_eq!(
            branch.final_output_guarantees().collect::<Vec<_>>(),
            vec![true, false]
        );
        // assert!(branch.final_output_guarantees().next().unwrap());
        oracle.fold_branch(branch);
        assert_eq!(
            oracle.output_guarantees().collect::<Vec<_>>(),
            vec![None, None]
        );
        assert_eq!(
            oracle.final_output_guarantees().collect::<Vec<_>>(),
            vec![true, false]
        );
        let mut branch = node.clone();
        branch.update(&[true], 0);
        assert_eq!(branch.output_guarantees().next().unwrap(), Some(true));
        // Still true because All predicates over 0 branches
        // assert!(branch.final_output_guarantees().next().unwrap());
        oracle.fold_branch(branch);
        assert_eq!(oracle.output_guarantees().next().unwrap(), Some(true));
        assert!(oracle.final_output_guarantees().next().unwrap());
        let mut branch = node.clone();
        branch.update(&[false], 0);
        assert_eq!(branch.output_guarantees().next().unwrap(), None);
        // assert!(branch.final_output_guarantees().next().unwrap());
        oracle.fold_branch(branch);
        assert_eq!(oracle.output_guarantees().next().unwrap(), Some(true));
        assert!(oracle.final_output_guarantees().next().unwrap());
    }

    #[test]
    fn all_once_exist_historically() {
        let exist_historically = Ctl::Exist(Box::new(Pmtl::Historically(
            Box::new(Pmtl::Atom(Ctl::Atom(0))),
            0..=Time::MAX,
        )));
        let ctl = Ctl::All(Box::new(Pmtl::Once(
            Box::new(Pmtl::Atom(exist_historically.clone())),
            0..=Time::MAX,
        )));
        let mut oracle = CtlOracle::new(&[], &[exist_historically, ctl]);
        // assert_eq!(
        //     oracle.final_output_guarantees().collect::<Vec<_>>(),
        //     vec![false, true]
        // );
        oracle.update(&[true], 0);
        // assert_eq!(
        //     oracle.final_output_guarantees().collect::<Vec<_>>(),
        //     vec![false, true]
        // );
        let node = oracle.clone();
        let mut branch = node.clone();
        branch.update(&[true], 0);
        // assert_eq!(
        //     oracle.final_output_guarantees().collect::<Vec<_>>(),
        //     vec![true, true]
        // );
        oracle.fold_branch(branch);
        assert_eq!(
            oracle.final_output_guarantees().collect::<Vec<_>>(),
            vec![true, true]
        );
        let mut branch = node.clone();
        branch.update(&[false], 0);
        // assert_eq!(
        //     branch.final_output_guarantees().collect::<Vec<_>>(),
        //     vec![false, true]
        // );
        oracle.fold_branch(branch);
        assert_eq!(
            oracle.final_output_guarantees().collect::<Vec<_>>(),
            vec![true, true]
        );
        // let mut branch = oracle.clone();
        // branch.update(&[true], 0);
        // // assert_eq!(branch.output_guarantees().next().unwrap(), None);
        // assert!(!branch.final_output_guarantees().next().unwrap());
        // oracle.fold_branch(branch);
        // // assert_eq!(oracle.output_guarantees().next().unwrap(), None);
        // assert!(!oracle.final_output_guarantees().next().unwrap());
    }

    #[test]
    fn exist_historically_all_once() {
        let exist_historically = Ctl::Exist(Box::new(Pmtl::Historically(
            Box::new(Pmtl::Atom(Ctl::Atom(0))),
            0..=Time::MAX,
        )));
        let ctl = Ctl::All(Box::new(Pmtl::Once(
            Box::new(Pmtl::Atom(exist_historically.clone())),
            0..=Time::MAX,
        )));
        let mut oracle = CtlOracle::new(&[], &[exist_historically, ctl]);
        // assert_eq!(
        //     oracle.final_output_guarantees().collect::<Vec<_>>(),
        //     vec![false, true]
        // );
        oracle.update(&[true], 0);
        // assert_eq!(
        //     oracle.final_output_guarantees().collect::<Vec<_>>(),
        //     vec![true, true]
        // );
        let node = oracle.clone();
        let mut branch = node.clone();
        branch.update(&[true], 0);
        // assert_eq!(
        //     oracle.final_output_guarantees().collect::<Vec<_>>(),
        //     vec![true, true]
        // );
        oracle.fold_branch(branch);
        assert_eq!(
            oracle.final_output_guarantees().collect::<Vec<_>>(),
            vec![true, true]
        );
        let mut branch = node.clone();
        branch.update(&[false], 0);
        // assert_eq!(
        //     branch.final_output_guarantees().collect::<Vec<_>>(),
        //     vec![false, true]
        // );
        oracle.fold_branch(branch);
        assert_eq!(
            oracle.final_output_guarantees().collect::<Vec<_>>(),
            vec![true, true]
        );
        // let mut branch = oracle.clone();
        // branch.update(&[true], 0);
        // // assert_eq!(branch.output_guarantees().next().unwrap(), None);
        // assert!(!branch.final_output_guarantees().next().unwrap());
        // oracle.fold_branch(branch);
        // // assert_eq!(oracle.output_guarantees().next().unwrap(), None);
        // assert!(!oracle.final_output_guarantees().next().unwrap());
    }
}
