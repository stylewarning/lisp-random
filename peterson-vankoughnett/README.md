# Peterson–VanKoughnett cochain engine

This repository was initially clanked out by AI, with substantial guidance and massaging from Robert.

An executable companion to [$H^* M_1^1$ via Devinatz–Hopkins](https://arxiv.org/html/2612.13530v1).
Use it to rederive the group action (§1), find or check a proposed correction
(§§2–4), and see what changes when you alter an input.
The numerical driver supports primes 5 and 7 and integer exponents, including
negative ones. For the first elastic lift, `symbolic p^2` works without choosing
a prime.

**Built with Coalton:** `coalton/xmath` supplies the finite fields, polynomials,
and linear algebra for these exact calculations.

## Examples

Run these examples from this directory after [setup](#setup-and-build).

Think of a *representative* as a proposed formula, a *coboundary* as its error
under the symmetries, and the *order* as the first power of $x$ at which that
error is visible.

### Derive the group action

```powershell
sbcl --script .\run.lisp 5 action
```

```text
Section 1.5: coefficients of g(u)/u in x=u1; B=b^p, C=c^p
  x^0: 1
  x^1: B
  x^5: -b
  x^6: c - C
  x^7: B
  x^8: 2*B^2
  x^9: 2*B^3
All degrees 0..9 agree with the section 1.6 action.
```

Here $x=u_1$, $B=b^5$, and $C=c^5$. The command derives the action from
[§1.5](https://arxiv.org/html/2612.13530v1#S1.SS5) and checks it against
[§1.6](https://arxiv.org/html/2612.13530v1#S1.SS6) through degree $2p-1$.
Only nonzero coefficients are printed.

### Find a correction

```powershell
sbcl --script .\run.lisp 5 h+ 5
```

```text
symbolic coboundary: d_8(h+ v^5) = 3 * v1^8 * g- v^4
recovered witness weights: 1, 2, -1, 2, 1, 1, 2, 3, 2, 3
```

With these ten weights, the coboundary vanishes through order 7. Its first
nonzero term gives $d_8(h_+v^5)=3v_1^8g_-v^4$ over $\mathbb F_5$.

### Change one coefficient

```powershell
sbcl --script .\run.lisp 5 h+ 5 --weights '0,2,-1,2,1,1,2,3,2,3'
```

```text
Candidate's first nonzero coboundary term: x^1 * (b1^5*b2)
This is a property of this representative, not necessarily a differential.
```

`--weights` checks your proposed correction. Changing just the first weight
from 1 to 0 leaves an error at **order 1** instead of order 8. The
differential hasn't changed; this representative no longer reveals it.

### Lift a zero-cochain and compare actions

```powershell
sbcl --script .\run.lisp 5 25 35
```

```text
order 25: add to the source
  -1 * x^24
obstructed at order 29
```

The command asks for a lift of $v^{25}$ through order 35. The corrected
representative $v^{25}(1-x^{24})$ cancels the order-25 error but is
obstructed at order 29. Compare the translation action at that order:

```powershell
sbcl --script .\run.lisp 5 25 29 translation
```

```text
order 25: add to the source
  -1 * x^24
invariant through order 29 (bounded result)
```

The same correction works through order 29 under translation. A bounded
lift is not a claim that the class survives at all orders.

### Check the first elastic lift for every prime

```powershell
sbcl --script .\run.lisp symbolic p^2
```

```text
For every prime p >= 5, v^(p^2):
order p^2: add -1 * x^(p^2 - 1) to the source
obstructed at order p^2 + p - 1; residual coefficient 2*b
```

This checks $v^{p^2}(1-x^{p^2-1})$ without instantiating a field or
interpolating numerical answers. Put $q=p^2$, $B=b^p$, and $Q=g(u)/u$.
The action on a source monomial $x^j$ uses the weight
$e=q(1-q)+(p-1)j$. On the correction, $e\equiv 1-p\pmod{q}$, so only
$Q/Q^p=1+Bx-2b x^p+O(x^{p+1})$ is needed. Its linear term cancels the
original order-$q$ error; the next term leaves $2b$ at $q+p-1$.

Why is this an obstruction rather than just a bad representative? Below
$2q$, a new correction can first contribute a multiple of $B$ at $j+1$
if $p\nmid j$, or of $b$ at $j+p$ if $p\mid j$ but $q\nmid j$. A positive
multiple of $q$ cannot contribute this early. There is at most one source
degree per case at each order, and $b$ and $B$ are independent as functions
on $\mathbb F_q$. At $q+p-1$ only a $B$ correction is available, so it
cannot cancel $2b$.

Use `symbolic p^2 translation` to check the other action: the same repair
has **zero** residual through $q+p-1$, with no claim beyond that window.
This symbolic mode covers this lift only, not the positive-degree families.

### Recover a scalar polynomial

```powershell
sbcl --script .\run.lisp 7 h+ law
```

```text
medium h+ c(r), coefficients in ascending powers of r: 0, 2, 2
```

Interpolating the measured scalars for $h_+v^{7r}$ gives
$c(r)=2r+2r^2=r(r+1)/4$ in $\mathbb F_7$, a law at this prime rather
than a proof for all primes.

### Distinguish induction from direct calculation

```powershell
sbcl --script .\run.lisp 5 g- -6
```

```text
Frobenius induction: d_149(g- v^-6) = unit * v1^149 * rho v^-31
2 step(s) from cochain-checked g- v^0 (d_5); target correction replayed.
```

The base case and target correction are checked directly. The page-149
result uses the paper's induction, not a direct calculation of the long
source cochain. `unit` means an unspecified nonzero scalar.

An incoming differential is reported differently:

```powershell
sbcl --script .\run.lisp 5 rho -1
```

```text
tower truncated at v1^5 by an incoming d_5 from g- v^0 (family rule)
```

This is a family-rule prediction about what hits $\rho v^{-1}$, not a
computed outgoing differential on that class.

## What is computed

For a zero-cochain $v^m$, where $v=u^{1-p^2}$, the engine searches for a
lift invariant under every first digit in $\mathbb F_{p^2}$. It reports
the repairs and the first obstruction, or the inclusive order through
which the lift works. If it needs an unknown action coefficient, it
reports `NeedJet`, not an obstruction.

For positive degree, use `PRIME FAMILY EXPONENT` with `h+`, `h-`, `g+`,
`g-`, or `rho` and the full exponent $m$ in $v^m$. A **symbolic coboundary**
checks the representative on every allowed tuple of group inputs, not just
a sample. Results that use Frobenius induction or a family rule are labeled
separately. Failure to find a correction in a chosen basis does not by
itself prove a class nontrivial.

The Devinatz–Hopkins coordinate-change theorem and the identification of
the cohomology generators (Theorem 17) are inputs to these calculations.

## Coalton API

After loading `load.lisp`, use `pv:analyze-v-power` for a
zero-cochain or `pv:positive-calculation` for a family. `pv:positive-route`
returns the paper's family rule without running a cochain calculation.
You can also recover a base-case certificate (page, scalar, and weights)
and check it without repeating the search:

```lisp
(in-package #:pv)
(coalton
  (let ((field (the (types:Proxy (ff:Fp ff:P5)) types:Proxy)))
    (do (cert <- (certify-seed field MediumPlusSeed 5))
        (replay-certificate field MediumPlusSeed 5 cert))))
;; Ok True
```

For the all-primes zero-cochain certificate, no field argument is needed:

```lisp
(in-package #:pv)
(coalton (replay-first-elastic LubinTate (certify-first-elastic LubinTate)))
;; True
```

`ElasticCertificate` contains the repair order, source monomial degree,
integer coefficient, and conclusion. Its degrees are integer polynomials
in $p$, so they can also be specialized with `coalton/xmath/polynomial:evaluate`.

## Setup and build

Use SBCL and the
[`stylewarning-numerics-library-redesign` branch of Coalton](https://github.com/coalton-lang/coalton/tree/stylewarning-numerics-library-redesign)
(tested at [`803fe361`](https://github.com/coalton-lang/coalton/commit/803fe361fb79c27e55f9814f58ad8ef5608efed5)).
Set `COALTON_HOME` to an existing checkout, or clone it here:

```powershell
git clone --depth 1 --single-branch --branch stylewarning-numerics-library-redesign https://github.com/coalton-lang/coalton.git .deps\coalton
```

For the clone above, install the dependencies once from this directory
in an SBCL session with Quicklisp loaded:

```lisp
(push (truename (make-pathname :directory '(:relative ".deps" "coalton")))
      asdf:*central-registry*)
(ql:quickload "coalton/xmath")
(uiop:quit)
```

Run the examples in a fresh Lisp. To run the source tests:

```powershell
sbcl --non-interactive --load .\load.lisp --eval "(asdf:test-system ':peterson-vankoughnett)"
```

### Build the release executable

Build on the target OS and architecture with GNU Make and SBCL:

```powershell
make release
.\build\pv.exe --help
```

Use `build\pv.exe` (or `build/pv` on Unix) in place of `sbcl --script run.lisp`
in any example. On Windows, keep `libzstd.dll` beside the executable if
the build supplies it. `make test` checks the release and `make clean`
removes the build products. Without Make, use `sbcl --script build.lisp release`.
