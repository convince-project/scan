use scan_core::{Oracle, OracleTree, Time};

use crate::Pmtl;
use crate::oracle::ValPmtl;

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum Ctl<V>
where
    V: Clone,
{
    All(Box<Pmtl<Ctl<V>>>),
    Exist(Box<Pmtl<Ctl<V>>>),
    Atom(V),
}

impl<V> Ctl<V>
where
    V: Clone,
{
    fn map<W: Clone, T: Fn(&V) -> W>(&self, f: &T) -> Ctl<W> {
        match self {
            Ctl::All(pmtl) => Ctl::All(Box::new(pmtl.map(&|c| c.map(f)))),
            Ctl::Exist(pmtl) => Ctl::Exist(Box::new(pmtl.map(&|c| c.map(f)))),
            Ctl::Atom(atom) => Ctl::Atom(f(atom)),
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) enum ValCtl<V>
where
    V: Clone,
{
    All(Box<ValPmtl<ValCtl<V>>>, Option<bool>),
    Exist(Box<ValPmtl<ValCtl<V>>>, Option<bool>),
    Atom(V, bool),
}

impl<V: Clone + 'static> From<&Ctl<V>> for ValCtl<V> {
    fn from(value: &Ctl<V>) -> Self {
        match value {
            Ctl::Atom(a) => ValCtl::Atom(a.clone(), false),
            Ctl::Exist(path_ctl) => {
                let valpmtl_ctl: ValPmtl<Ctl<V>> = path_ctl.as_ref().into();
                let valpmtl_valctl = valpmtl_ctl.map(&|ctl| ValCtl::from(ctl));
                let val = valpmtl_valctl.ctl_valuation(0);
                ValCtl::Exist(Box::new(valpmtl_valctl), val)
            }
            Ctl::All(path_ctl) => {
                let valpmtl_ctl: ValPmtl<Ctl<V>> = path_ctl.as_ref().into();
                let valpmtl_valctl = valpmtl_ctl.map(&|ctl| ValCtl::from(ctl));
                let val = valpmtl_valctl.ctl_valuation(0);
                ValCtl::All(Box::new(valpmtl_valctl), val)
            }
        }
    }
}

impl<V: Clone> ValCtl<V> {
    // From Ulus 2024: Online monitoring of metric temporal logic using sequential networks. Link: <http://arxiv.org/abs/1901.00175v2>
    pub fn output(&self, time: Time) -> bool {
        match self {
            ValCtl::Atom(_atom, b) => *b,
            ValCtl::Exist(val_path_ctl, _val) => val_path_ctl.output(time),
            ValCtl::All(val_path_ctl, _val) => val_path_ctl.output(time),
        }
    }

    pub fn update_state<S: Fn(&mut V) -> bool>(&mut self, state: &S, time: Time) {
        match self {
            ValCtl::Atom(atom, b) => {
                *b = state(atom);
            }
            ValCtl::Exist(val_path_ctl, val) => {
                val_path_ctl.update_state(
                    &|f: &mut ValCtl<V>| {
                        f.update_state(state, time);
                        f.output(time)
                    },
                    time,
                );
                if let Some(val_path) = val_path_ctl.ctl_valuation(time) {
                    if let Some(val) = val {
                        *val = *val || val_path;
                    } else {
                        *val = Some(val_path);
                    }
                }
            }
            ValCtl::All(val_path_ctl, val) => {
                val_path_ctl.update_state(
                    &|f: &mut ValCtl<V>| {
                        f.update_state(state, time);
                        f.output(time)
                    },
                    time,
                );
                if let Some(val_path) = val_path_ctl.ctl_valuation(time) {
                    if let Some(val) = val {
                        *val = *val && val_path;
                    } else {
                        *val = Some(val_path);
                    }
                }
            }
        }
    }

    pub fn update_time(&mut self, time: Time) {
        match self {
            ValCtl::Exist(val_pmtl, val) => {
                val_pmtl.update_time(time);
                if let Some(val_path) = val_pmtl.ctl_valuation(time) {
                    if let Some(val) = val {
                        *val = *val || val_path;
                    } else {
                        *val = Some(val_path);
                    }
                }
            }
            ValCtl::All(val_pmtl, val) => {
                val_pmtl.update_time(time);
                if let Some(val_path) = val_pmtl.ctl_valuation(time) {
                    if let Some(val) = val {
                        *val = *val && val_path;
                    } else {
                        *val = Some(val_path);
                    }
                }
            }
            _ => {
                // nothing to do
            }
        }
    }

    // Represents the knowledge that the given formula is always true, or always false, from the current moment.
    pub fn valuation(&self) -> Option<bool> {
        match self {
            ValCtl::Atom(_, _) => None,
            ValCtl::Exist(_val_path_ctl, val) => *val,
            ValCtl::All(_val_path_ctl, val) => *val,
        }
    }

    pub fn final_valuation(&self) -> bool {
        match self {
            ValCtl::Atom(_atom, b) => *b,
            ValCtl::Exist(_val_path_ctl, val) => val.unwrap_or(false),
            ValCtl::All(_val_path_ctl, val) => val.unwrap_or(true),
        }
    }

    pub fn fold_branch(&mut self, closed_formula: Self, time: Time) {
        match self {
            ValCtl::Exist(val_path_ctl, val)
                if let ValCtl::Exist(closed_val_ctl, closed_val) = closed_formula =>
            {
                let closed_val = closed_val.unwrap_or(false) || closed_val_ctl.output(time);
                val_path_ctl.fold_branch(*closed_val_ctl, time);
                if closed_val {
                    *val = Some(true);
                } else {
                    let new_val = val_path_ctl.ctl_valuation(time);
                    if new_val.is_some() {
                        *val = new_val;
                    }
                }
            }
            ValCtl::All(val_path_ctl, val)
                if let ValCtl::All(closed_val_ctl, closed_val) = closed_formula =>
            {
                let closed_val = closed_val.unwrap_or(true) && closed_val_ctl.output(time);
                val_path_ctl.fold_branch(*closed_val_ctl, time);
                if !closed_val {
                    *val = Some(false);
                } else {
                    let new_val = val_path_ctl.ctl_valuation(time);
                    if new_val.is_some() {
                        *val = new_val;
                    }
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
}

impl CtlOracle {
    /// Creates an oracle from assumes and guarantees CMTL formulae.
    pub fn new(assumes: &[Ctl<usize>], guarantees: &[Ctl<usize>]) -> Self {
        Self {
            assumes: assumes.iter().map(|f| f.into()).collect(),
            guarantees: guarantees.iter().map(|f| f.into()).collect(),
            time: 0,
        }
    }
}

impl OracleTree for CtlOracle {
    fn fold_branch(&mut self, closed: Self) {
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
        self.assumes.iter().map(move |f| f.final_valuation())
    }

    #[inline]
    fn final_output_guarantees(&self) -> impl Iterator<Item = bool> {
        self.guarantees.iter().map(move |f| f.final_valuation())
    }

    // From Ulus 2024: Online monitoring of metric temporal logic using sequential networks. Link: <http://arxiv.org/abs/1901.00175v2>
    fn update_state(&mut self, state: &[bool]) {
        for f in self.assumes.iter_mut() {
            f.update_state(&|i: &mut usize| state[*i], self.time)
        }
        for f in self.guarantees.iter_mut() {
            f.update_state(&|i: &mut usize| state[*i], self.time)
        }
    }

    // From Ulus 2024: Online monitoring of metric temporal logic using sequential networks. Link: <http://arxiv.org/abs/1901.00175v2>
    fn update_time(&mut self, time: Time) {
        self.time = time;
        for f in self.assumes.iter_mut() {
            f.update_time(time)
        }
        for f in self.guarantees.iter_mut() {
            f.update_time(time)
        }
    }
}
