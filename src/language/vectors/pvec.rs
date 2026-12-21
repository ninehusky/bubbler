use super::SemVec;

/// A predicate vector: boolean judgments of a predicate
/// under the fuzzing environment.
pub type PVec = SemVec<bool>;

impl PVec {
    /// Check logical implication between predicate vectors.
    ///
    /// Semantics:
    ///   p ⇒ q  iff  ∀i. p[i] → q[i]
    ///
    /// This is the core check used during implication discovery.
    pub fn implies(&self, other: &PVec) -> bool {
        self.iter().zip(other.iter()).all(|(p, q)| !*p || *q)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn pvec(bits: &[bool]) -> PVec {
        bits.iter().copied().collect()
    }

    #[test]
    fn implies_matches_truth_table() {
        for (p, q, expected) in [
            (false, false, true),
            (false, true, true),
            (true, false, false),
            (true, true, true),
        ] {
            assert_eq!(
                pvec(&[p]).implies(&pvec(&[q])),
                expected,
                "{p} -> {q} should be {expected}"
            );
        }
    }

    #[test]
    fn implies_must_hold_at_every_index() {
        // Think `x < 1` and `x < 2`, evaluated at x = 0, 1, 2.
        let lt_one = pvec(&[true, false, false]);
        let lt_two = pvec(&[true, true, false]);

        assert!(lt_one.implies(&lt_two));
        assert!(!lt_two.implies(&lt_one));
    }
}
