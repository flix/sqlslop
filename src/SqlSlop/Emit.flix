///
/// `Emit[t]` lets a traversal hand out values one at a time without
/// building a collection or taking a callback. The consumer handles it.
///
pub mod SqlSlop.Emit {

    pub eff Emit[t] {
        def emit(x: t): Unit
    }

    ///
    /// Runs `f` and collects everything it emits, in order.
    ///
    pub def collect(f: Unit -> Unit \ ef): List[t] \ (ef - Emit[t]) = region rc {
        let buf = MutList.empty(rc);
        run {
            f()
        } with handler Emit {
            def emit(x, k) = { MutList.push(x, buf); k() }
        };
        MutList.toList(buf)
    }

    ///
    /// Runs `f` and counts how many values it emits.
    ///
    pub def count(f: Unit -> Unit \ ef): Int32 \ (ef - Emit[t]) = region rc {
        let n = Ref.fresh(rc, 0);
        run {
            f()
        } with handler Emit {
            def emit(_x, k) = { Ref.put(Ref.get(n) + 1, n); k() }
        };
        Ref.get(n)
    }

}
