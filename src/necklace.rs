use std::fmt;
use std::fmt::{Binary, Display};
use std::ops::{Add, Div};

use divisors;
use num_traits::{PrimInt, Unsigned};
use number_theory::NumberTheory;

#[derive(Debug)]
pub struct Necklace<T> {
    pub n:     usize,
    pub value: T,
}

impl<T: PrimInt + Unsigned> Necklace<T> {
    pub fn is_onset_at(&self, bit_index: usize) -> bool {
        ((self.value >> (self.n - 1 - bit_index)) & T::one()).is_one()
    }
}

impl<T: Binary + Display> Display for Necklace<T> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{:0width$b}", self.value, width = self.n)
    }
}

pub struct NecklaceIterator<T>
where
    T: Unsigned,
{
    n:         usize,
    mask:      T,
    necklaces: Vec<Necklace<T>>,
}

impl<T> NecklaceIterator<T>
where
    T: PrimInt + Unsigned,
{
    pub fn new(n: usize) -> Self {
        let mask: T = if n == 0 {
            T::zero()
        } else {
            (T::one() << n) - T::one()
        };
        Self {
            n,
            mask,
            necklaces: vec![Necklace {
                n,
                value: T::zero(),
            }],
        }
    }

    fn sigma(&self, x: T) -> T {
        (x << 1) % self.mask
    }

    fn tau(&self, x: T) -> T {
        x ^ T::one()
    }

    fn search(&mut self, necklace: T) {
        if necklace == self.mask {
            return;
        }
        let mut rotated = necklace;
        for _ in 1..self.n {
            rotated = self.sigma(rotated);
            let candidate = self.tau(rotated);
            if !self.is_necklace(candidate) {
                break;
            }
            self.necklaces.push(Necklace {
                n:     self.n,
                value: candidate,
            });
            if candidate == self.mask {
                break;
            }
        }
    }

    fn is_necklace(&self, candidate: T) -> bool {
        if candidate == self.mask {
            return true;
        }
        let mut rotated = candidate;
        for _ in 1..self.n {
            rotated = self.sigma(rotated);
            if rotated < candidate {
                return false;
            }
        }
        true
    }
}

impl<T> Iterator for NecklaceIterator<T>
where
    T: PrimInt + Unsigned,
{
    type Item = Necklace<T>;

    fn next(&mut self) -> Option<Self::Item> {
        if let Some(necklace) = self.necklaces.pop() {
            if necklace.value.is_zero() {
                self.necklaces.push(Necklace {
                    n:     necklace.n,
                    value: T::one(),
                });
            } else {
                self.search(necklace.value);
            }

            return Some(Necklace {
                n:     necklace.n,
                value: necklace.value.reverse_bits()
                    >> (size_of::<T>() * 8 - self.n),
            });
        }

        None
    }
}

// https://oeis.org/A000031
pub fn num_necklaces(length: usize) -> usize {
    if length == 0 {
        return 1;
    }

    divisors::get_divisors(length)
        .iter()
        .map(|&d| d.euler_totient() * (1 << (length / d)))
        .sum::<usize>()
        .add(1 << length)
        .add(2 * length.euler_totient())
        .div(length)
}

#[test]
fn test_num_necklaces() {
    assert_eq!(num_necklaces(0_usize), 1);
    assert_eq!(num_necklaces(2_usize), 4);
    assert_eq!(num_necklaces(4_usize), 6);
    assert_eq!(num_necklaces(8_usize), 36);
    assert_eq!(num_necklaces(16_usize), 4116);
}
