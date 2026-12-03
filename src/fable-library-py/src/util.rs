use pyo3::class::basic::CompareOp;
use pyo3::{prelude::*, types::PyAnyMethods};

/// Helper class for default comparison using Python's built-in comparison
#[pyclass(module = "fable")]
pub struct DefaultComparer;

#[pymethods]
impl DefaultComparer {
    #[new]
    pub fn new() -> PyResult<Self> {
        Ok(DefaultComparer)
    }

    pub fn __call__(
        &self,
        _py: Python<'_>,
        x: &Bound<'_, PyAny>,
        y: &Bound<'_, PyAny>,
    ) -> PyResult<i32> {
        // Use Python's built-in comparison: (x > y) - (x < y)
        let gt = x.rich_compare(y, CompareOp::Gt)?.is_truthy()?;
        let lt = x.rich_compare(y, CompareOp::Lt)?.is_truthy()?;

        Ok(if gt {
            1
        } else if lt {
            -1
        } else {
            0
        })
    }
}

const MIN_RUN: usize = 8;

// `slice::sort_by` panics when the comparer is not a total order, and a Python comparer can raise.
// `is_less(later, earlier)` follows the positions in `v`; after an error `v` is in an unspecified order.
pub fn stable_sort_by<T, F>(v: &mut [T], mut is_less: F) -> PyResult<()>
where
    T: Copy,
    F: FnMut(T, T) -> PyResult<bool>,
{
    let len = v.len();
    if len < 2 {
        return Ok(());
    }

    let mut runs: Vec<usize> = Vec::new();
    let mut lo = 0;
    while lo < len {
        let mut hi = lo + 1;
        if hi < len {
            let descending = is_less(v[hi], v[lo])?;
            hi += 1;
            while hi < len && is_less(v[hi], v[hi - 1])? == descending {
                hi += 1;
            }
            if descending {
                v[lo..hi].reverse();
            }
        }

        let min_hi = len.min(lo + MIN_RUN);
        while hi < min_hi {
            let item = v[hi];
            let mut pos = hi;
            while pos > lo && is_less(item, v[pos - 1])? {
                pos -= 1;
            }
            v.copy_within(pos..hi, pos + 1);
            v[pos] = item;
            hi += 1;
        }

        runs.push(hi);
        lo = hi;
    }

    if runs.len() == 1 {
        return Ok(());
    }

    let mut buffer = v.to_vec();
    let mut src: &mut [T] = v;
    let mut dst: &mut [T] = &mut buffer;
    let mut sorted_in_buffer = false;

    while runs.len() > 1 {
        let mut merged = 0;
        let mut lo = 0;
        let mut run = 0;
        while run < runs.len() {
            let mid = runs[run];
            let hi = if run + 1 < runs.len() {
                runs[run + 1]
            } else {
                mid
            };
            let (mut i, mut j, mut k) = (lo, mid, lo);

            if mid < hi && is_less(src[mid], src[mid - 1])? {
                while i < mid && j < hi {
                    if is_less(src[j], src[i])? {
                        dst[k] = src[j];
                        j += 1;
                    } else {
                        dst[k] = src[i];
                        i += 1;
                    }
                    k += 1;
                }
            }

            let left = mid - i;
            dst[k..k + left].copy_from_slice(&src[i..mid]);
            dst[k + left..hi].copy_from_slice(&src[j..hi]);

            runs[merged] = hi;
            merged += 1;
            run += 2;
            lo = hi;
        }
        runs.truncate(merged);
        std::mem::swap(&mut src, &mut dst);
        sorted_in_buffer = !sorted_in_buffer;
    }

    if sorted_in_buffer {
        dst.copy_from_slice(src);
    }
    Ok(())
}
