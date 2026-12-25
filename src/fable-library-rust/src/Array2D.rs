pub mod Array2D_ {
    use crate::Global_::SR::{arraysHadDifferentLengths, indexOutOfBounds, inputMustBeNonNegative};
    use crate::List_::{toArray as list_to_array, List};
    use crate::NativeArray_::{array_from, Array};
    use crate::Native_::{partial_compare, seq_to_iter, Func1, Func2, Func3, Hashable, LrcPtr, Seq, Vec};
    use core::cmp::Ordering;

    #[derive(Clone, Default, Eq, Hash, PartialEq)]
    pub struct MutArray2D<T> {
        length1: i32,
        length2: i32,
        data: Array<T>,
    }

    pub type Array2D<T> = LrcPtr<MutArray2D<T>>;

    impl<T: Clone> MutArray2D<T> {
        fn index(&self, i: i32, j: i32) -> i32 {
            if i < 0 || i >= self.length1 || j < 0 || j >= self.length2 {
                panic!("{}", indexOutOfBounds());
            }
            i * self.length2 + j
        }

        fn get(&self, i: i32, j: i32) -> T {
            self.data[self.index(i, j)].clone()
        }

        fn set(&self, i: i32, j: i32, value: T) {
            let index = self.index(i, j) as usize;
            self.data.get_mut()[index] = value;
        }
    }

    impl<T: Clone + PartialOrd> MutArray2D<T> {
        fn compare_to(&self, other: &Self) -> Ordering {
            self.length1
                .cmp(&other.length1)
                .then(self.length2.cmp(&other.length2))
                .then_with(|| {
                    self.data
                        .iter()
                        .zip(other.data.iter())
                        .map(|(x, y)| partial_compare(x, y))
                        .find(|res| res.is_ne())
                        .unwrap_or(Ordering::Equal)
                })
        }
    }

    impl<T: Clone + PartialOrd> PartialOrd for MutArray2D<T> {
        fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
            Some(self.compare_to(other))
        }
    }

    impl<T: Clone + Ord> Ord for MutArray2D<T> {
        fn cmp(&self, other: &Self) -> Ordering {
            self.compare_to(other)
        }
    }

    impl<T: Clone + core::fmt::Debug> core::fmt::Display for MutArray2D<T> {
        fn fmt(&self, f: &mut core::fmt::Formatter) -> core::fmt::Result {
            write!(f, "[")?;
            for i in 0..self.length1 {
                write!(f, "{}", if i == 0 { "[" } else { "\n [" })?;
                for j in 0..self.length2 {
                    write!(f, "{}{:?}", if j == 0 { "" } else { "; " }, self.get(i, j))?;
                }
                write!(f, "]")?;
            }
            write!(f, "]")
        }
    }

    impl<T: Clone + core::fmt::Debug> core::fmt::Debug for MutArray2D<T> {
        fn fmt(&self, f: &mut core::fmt::Formatter) -> core::fmt::Result {
            core::fmt::Display::fmt(self, f)
        }
    }

    impl<T: Clone + Hashable> Hashable for MutArray2D<T> {
        fn getHashCode(&self) -> i32 {
            let sizes = self.length1.wrapping_mul(31).wrapping_add(self.length2);
            sizes.wrapping_mul(31).wrapping_add(self.data.getHashCode())
        }
    }

    pub fn compareTo<T: Clone + PartialOrd>(source1: Array2D<T>, source2: Array2D<T>) -> i32 {
        source1.compare_to(&source2) as i32
    }

    fn from_fn<T: Clone>(length1: i32, length2: i32, f: impl Fn(i32, i32) -> T) -> Array2D<T> {
        if length1 < 0 || length2 < 0 {
            panic!("{}", inputMustBeNonNegative());
        }
        let mut data = Vec::with_capacity(length1 as usize * length2 as usize);
        for i in 0..length1 {
            for j in 0..length2 {
                data.push(f(i, j));
            }
        }
        LrcPtr::new(MutArray2D { length1, length2, data: array_from(data) })
    }

    pub fn initialize<T: Clone + 'static>(
        length1: i32,
        length2: i32,
        f: Func2<i32, i32, T>,
    ) -> Array2D<T> {
        from_fn(length1, length2, |i, j| f(i, j))
    }

    pub fn create<T: Clone>(length1: i32, length2: i32, value: T) -> Array2D<T> {
        from_fn(length1, length2, |_, _| value.clone())
    }

    pub fn zeroCreate<T: Clone>(length1: i32, length2: i32, zero: T) -> Array2D<T> {
        create(length1, length2, zero)
    }

    fn from_rows<T: Clone>(rows: Vec<Vec<T>>) -> Array2D<T> {
        let length2 = rows.first().map_or(0, |row| row.len());
        if rows.iter().any(|row| row.len() != length2) {
            panic!("{}", arraysHadDifferentLengths());
        }
        from_fn(rows.len() as i32, length2 as i32, |i, j| rows[i as usize][j as usize].clone())
    }

    pub fn ofRows<T: Clone + 'static>(rows: Seq<Seq<T>>) -> Array2D<T> {
        from_rows(seq_to_iter(rows).map(|row| seq_to_iter(row).collect()).collect())
    }

    pub fn ofArrays<T: Clone + 'static>(rows: Seq<Array<T>>) -> Array2D<T> {
        from_rows(seq_to_iter(rows).map(|row| row.to_vec()).collect())
    }

    pub fn ofLists<T: Clone + 'static>(rows: Seq<List<T>>) -> Array2D<T> {
        from_rows(seq_to_iter(rows).map(|row| list_to_array(row).to_vec()).collect())
    }

    pub fn asArray<T: Clone>(source: Array2D<T>) -> Array<T> {
        source.data.clone()
    }

    pub fn length<T: Clone>(source: Array2D<T>) -> i32 {
        source.length1 * source.length2
    }

    pub fn length1<T: Clone>(source: Array2D<T>) -> i32 {
        source.length1
    }

    pub fn length2<T: Clone>(source: Array2D<T>) -> i32 {
        source.length2
    }

    pub fn rank<T: Clone>(_source: Array2D<T>) -> i32 {
        2
    }

    pub fn getLength<T: Clone>(source: Array2D<T>, dimension: i32) -> i32 {
        match dimension {
            0 => source.length1,
            1 => source.length2,
            _ => panic!("{}", indexOutOfBounds()),
        }
    }

    pub fn getLowerBound<T: Clone>(source: Array2D<T>, dimension: i32) -> i32 {
        getLength(source, dimension);
        0
    }

    pub fn getUpperBound<T: Clone>(source: Array2D<T>, dimension: i32) -> i32 {
        getLength(source, dimension) - 1
    }

    pub fn getItem<T: Clone>(source: Array2D<T>, i: i32, j: i32) -> T {
        source.get(i, j)
    }

    pub fn setItem<T: Clone>(target: Array2D<T>, i: i32, j: i32, value: T) {
        target.set(i, j, value)
    }

    pub fn iterate<T: Clone + 'static>(f: Func1<T, ()>, source: Array2D<T>) {
        iterateIndexed(Func3::new(move |_, _, x| f(x)), source)
    }

    pub fn iterateIndexed<T: Clone + 'static>(f: Func3<i32, i32, T, ()>, source: Array2D<T>) {
        for i in 0..source.length1 {
            for j in 0..source.length2 {
                f(i, j, source.get(i, j));
            }
        }
    }

    pub fn map<T: Clone + 'static, U: Clone + 'static>(
        f: Func1<T, U>,
        source: Array2D<T>,
    ) -> Array2D<U> {
        from_fn(source.length1, source.length2, |i, j| f(source.get(i, j)))
    }

    pub fn mapIndexed<T: Clone + 'static, U: Clone + 'static>(
        f: Func3<i32, i32, T, U>,
        source: Array2D<T>,
    ) -> Array2D<U> {
        from_fn(source.length1, source.length2, |i, j| f(i, j, source.get(i, j)))
    }

    pub fn copy<T: Clone>(source: Array2D<T>) -> Array2D<T> {
        from_fn(source.length1, source.length2, |i, j| source.get(i, j))
    }

    pub fn copyTo<T: Clone>(
        source: Array2D<T>,
        sourceIndex1: i32,
        sourceIndex2: i32,
        target: Array2D<T>,
        targetIndex1: i32,
        targetIndex2: i32,
        count1: i32,
        count2: i32,
    ) {
        let check = |index: i32, count: i32, length: i32| {
            if index < 0 || count < 0 || index + count > length {
                panic!("{}", indexOutOfBounds());
            }
        };
        check(sourceIndex1, count1, source.length1);
        check(sourceIndex2, count2, source.length2);
        check(targetIndex1, count1, target.length1);
        check(targetIndex2, count2, target.length2);
        for i in 0..count1 {
            for j in 0..count2 {
                let value = source.get(sourceIndex1 + i, sourceIndex2 + j);
                target.set(targetIndex1 + i, targetIndex2 + j, value);
            }
        }
    }

    fn get_range(start: Option<i32>, finish: Option<i32>, length: i32) -> (i32, i32) {
        let first = start.unwrap_or(0).max(0);
        let last = finish.unwrap_or(length - 1).min(length - 1);
        (first, (last - first + 1).max(0))
    }

    fn get_target_range(start: Option<i32>, finish: Option<i32>, length: i32) -> (i32, i32) {
        let first = start.unwrap_or(0);
        let last = finish.unwrap_or(length - 1);
        (first, (last - first + 1).max(0))
    }

    pub fn getSlice<T: Clone>(
        source: Array2D<T>,
        start1: Option<i32>,
        finish1: Option<i32>,
        start2: Option<i32>,
        finish2: Option<i32>,
    ) -> Array2D<T> {
        let (first1, count1) = get_range(start1, finish1, source.length1);
        let (first2, count2) = get_range(start2, finish2, source.length2);
        from_fn(count1, count2, |i, j| source.get(first1 + i, first2 + j))
    }

    pub fn getSliceFixed1<T: Clone>(
        source: Array2D<T>,
        index1: i32,
        start2: Option<i32>,
        finish2: Option<i32>,
    ) -> Array<T> {
        let (first, count) = get_range(start2, finish2, source.length2);
        array_from((0..count).map(|j| source.get(index1, first + j)).collect())
    }

    pub fn getSliceFixed2<T: Clone>(
        source: Array2D<T>,
        start1: Option<i32>,
        finish1: Option<i32>,
        index2: i32,
    ) -> Array<T> {
        let (first, count) = get_range(start1, finish1, source.length1);
        array_from((0..count).map(|i| source.get(first + i, index2)).collect())
    }

    pub fn setSlice<T: Clone>(
        target: Array2D<T>,
        start1: Option<i32>,
        finish1: Option<i32>,
        start2: Option<i32>,
        finish2: Option<i32>,
        source: Array2D<T>,
    ) {
        let (first1, count1) = get_target_range(start1, finish1, target.length1);
        let (first2, count2) = get_target_range(start2, finish2, target.length2);
        for i in 0..count1 {
            for j in 0..count2 {
                target.set(first1 + i, first2 + j, source.get(i, j));
            }
        }
    }

    pub fn setSliceFixed1<T: Clone>(
        target: Array2D<T>,
        index1: i32,
        start2: Option<i32>,
        finish2: Option<i32>,
        source: Array<T>,
    ) {
        let (first, count) = get_range(start2, finish2, target.length2);
        for j in 0..count {
            target.set(index1, first + j, source[j].clone());
        }
    }

    pub fn setSliceFixed2<T: Clone>(
        target: Array2D<T>,
        start1: Option<i32>,
        finish1: Option<i32>,
        index2: i32,
        source: Array<T>,
    ) {
        let (first, count) = get_range(start1, finish1, target.length1);
        for i in 0..count {
            target.set(first + i, index2, source[i].clone());
        }
    }
}
