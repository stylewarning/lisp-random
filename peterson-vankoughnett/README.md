# Peterson–VanKoughnett cochain engine

This repository was initially clanked out by AI, with substantial guidance and massaging from Robert.

An executable companion to [$H^* M_1^1$ via Devinatz–Hopkins](https://arxiv.org/html/2612.13530v1).
Use it to rederive the group action (§1), find or check a proposed correction
(§§2–4), and see what changes when you alter an input.
The driver supports primes 5 and 7 and ordinary integer exponents,
including negative ones. It distinguishes a computed cochain from an answer
obtained using a theorem in the paper.

## Examples

Run these examples from this directory after [setup](#setup-and-build).
Compiler startup messages are omitted from the outputs below.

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

This derives the coefficients of $g(u)/u$ from the §1.5 coordinate change
at prime 5, then compares them with the §1.6 formula used by the engine.
Here $x=u_1$, $B=b^5$, and $C=c^5$. Only nonzero coefficients are printed,
but **every** coefficient through degree 9 is checked. Nothing beyond that
precision is claimed.

### Find a correction

```powershell
sbcl --script .\run.lisp 5 h+ 5
```

```text
symbolic coboundary: d_8(h+ v^5) = 3 * v1^8 * g- v^4
recovered witness weights: 1, 2, -1, 2, 1, 1, 2, 3, 2, 3
```

The solver finds ten correction coefficients, in the order of
`medium-directions` in `one-line.ct`. With those corrections, the coboundary
vanishes through order 7; its order-8 term gives
$d_8(h_+v^5)=3v_1^8g_-v^4$. The scalar is computed in $\mathbb F_5$.
The engine reconstructs the corrected cochain and checks its coboundary
symbolically, rather than merely returning the predicted page.

### Change one coefficient

```powershell
sbcl --script .\run.lisp 5 h+ 5 --weights '0,2,-1,2,1,1,2,3,2,3'
```

```text
Candidate's first nonzero coboundary term: x^1 * (b1^5*b2)
This is a property of this representative, not necessarily a differential.
```

`--weights` bypasses the solver. Changing just the first weight from 1 to 0
removes the $xc^p$ correction. The error now appears at **order 1**, as
$xb_1^5b_2$; the subscripts distinguish the two group inputs. Restoring that
weight restores cancellation through order 7. A bad representative does not
change the differential; it shows why the correction was needed to see it.

### Lift a zero-cochain and compare actions

```powershell
sbcl --script .\run.lisp 5 25 35
```

```text
order 25: add to the source
  -1 * x^24
obstructed at order 29
```

The inputs request a lift of $v^{25}$ at prime 5 through order 35.
The engine finds $v^{25}(1-x^{24})$: the correction cancels the order-25
error, but no allowed further correction cancels the order-29 obstruction.
Neither the repair nor its stopping order is an input.

Change to the comparison action:

```powershell
sbcl --script .\run.lisp 5 25 29 translation
```

```text
order 25: add to the source
  -1 * x^24
invariant through order 29 (bounded result)
```

The same correction now works through order 29. This is a bounded
invariance check, **not** a claim that the class survives at all orders.

### Recover a scalar polynomial

```powershell
sbcl --script .\run.lisp 7 h+ law
```

```text
medium h+ c(r), coefficients in ascending powers of r: 0, 2, 2
```

The engine computes the medium $h_+v^{7r}$ cases for every eligible unit
residue $r$ at prime 7, then interpolates the measured scalars. The three
numbers mean $c(r)=0+2r+2r^2=r(r+1)/4$ in $\mathbb F_7$.
This recovers a law at this prime, not a proof for all primes.

### Distinguish induction from direct calculation

```powershell
sbcl --script .\run.lisp 5 g- -6
```

```text
Frobenius induction: d_149(g- v^-6) = unit * v1^149 * rho v^-31
2 step(s) from cochain-checked g- v^0 (d_5); target correction replayed.
```

This transports a directly checked base case through two induction steps.
`unit` means an unspecified nonzero scalar. The engine checks the target
correction, but uses the paper's source-change identities rather than
reconstructing and checking the entire long source cochain.

An incoming differential is reported differently:

```powershell
sbcl --script .\run.lisp 5 rho -1
```

```text
tower truncated at v1^5 by an incoming d_5 from g- v^0 (family rule)
```

The $v_1$-tower on $\rho v^{-1}$ is cut off at $v_1^5$ by a differential
from $g_-v^0$. This query uses the family rule; it does not compute an
outgoing differential on $\rho v^{-1}$.

## What is computed

### Where the symmetry formulas come from

`crystalline.ct` is an independent calculation of the §1.6 action to the
precision used in this paper. It takes the **linear** crystalline action and
the period recurrence of [§1.5](https://arxiv.org/html/2612.13530v1#S1.SS5)
as inputs, not the printed coefficients or the truncated logarithm.

Set $x=py$, $F(y)=f(py)$, and $H(y)=f_1(py)/p$. The period recurrence
modulo $p^{2p}$ gives $F(y)=1+p^p y^{p+1}$ and $H(y)=y$. Put
$W=\alpha F+p\bar\beta H$ and $D=\bar\alpha H+\beta F$. If $Q=g(u)/u$
in the scaled variable, the coordinate change says $Q F(Z)=W$ and $QZ=D$.
In the correction term $p^p D^{p+1}Q^{-p}$ one can replace $Q$ by $W$:
they already agree modulo $p^p$. The implementation does the expansion over
integer polynomials in the lifts $\beta$, $\bar\beta$, $(\alpha-1)/p$ and
$(\bar\alpha-1)/p$. It divides each coefficient of $y^j$ **exactly** by
$p^j$ before reducing modulo $p$. This determines degrees $0$ through
$2p-1$, not degree $2p$. The cobar engine keeps the faster published formula
for repeated use; the two paths are checked symbolically, not by choosing a
handful of group elements.

### Zero-cochains

Write $x=u_1$, $v=u^{1-p^2}$, and normalize a representative to $u^w f(x)$
with $f(0)=1$. On the strict subgroup in the paper the coefficient field is
fixed, $g(u)=uQ_g(x)$, and invariance of $v_1$ gives $g(x)=xQ_g(x)^{p-1}$.
Thus a single source monomial contributes

$$
\delta_g(u^w x^j)/u^w=x^j\bigl(Q_g(x)^{w+(p-1)j}-1\bigr).
$$

- **`action.ct`** computes any requested coefficient of this coboundary.
  If the exponent is $p^s t$ with $p\nmid t$, Frobenius stretches indices
  by $p^s$. Only corresponding coefficients of $Q_g^t$ are needed. Jets
  have explicit precision: an omitted coefficient is *unknown*, not zero.
  Both the scalar and symbolic actions check the required input precision
  before passing the coefficient count (inclusive degree plus one) to
  xmath's `pow-low`.
- **`lift.ct`** maintains a representative plus a basis of all changes still
  allowed by earlier equations. At degree $n$, only one new possible source
  term, $x^{n-1}$, can enter. Each supplied action cuts this affine space by
  one linear equation over the field. An inconsistent row returns the last
  lift that worked for *all* actions, before attempting this degree.
- **`height-two.ct`** uses the branch's certified finite-field extensions
  and enumerates every $b\in\mathbb F_{p^2}$, not just $b\in\mathbb F_p$.
  The input is the [§1.6 action](https://arxiv.org/html/2612.13530v1#S1.SS6)
  $Q_b=1+b^p x-bx^p\bmod x^{p+1}$. The comparison uses $+bx^p$ instead:
  it is the jet of the action $x\mapsto x/(1+b^p x)$ with $v_1$ fixed.

The zero-cochain API is `pv:analyze-v-power` (either built-in field and model) or
`pv:lift-invariant` (your own list of `pv:action-jet`s and weight). It returns
`ObstructedAt` or `LiftedThrough` with the representative and individual
`Repair`s, or `Err (NeedJet supplied required)` when the termwise calculation
requests an unprovided action coefficient. All degrees are inclusive. A
bounded lift is **not** a permanent-cycle certificate.

### Positive-degree calculations

Use `PRIME FAMILY EXPONENT`, where `FAMILY` is `h+`, `h-`, `g+`, `g-` or
`rho`. The exponent is the entire $m$ in $v^m$, not its unit part. Outgoing
base cases are computed as follows:

| Source | What the engine does |
| --- | --- |
| $h_-v^{rp}$ | Searches for the coefficients of $\bar b^j x^{j-1}$ and recovers the truncated logarithm; identifies the $g_+$ residual. |
| $h_+v^r$, $r\not\equiv0,-1\bmod p$ | Solves for two correction coefficients and identifies the $g_-$ residual. |
| $h_+v^{rp}$, $r\not\equiv0,-1\bmod p$ | Solves for ten coefficients while scanning filtration; replays the lift and measures the page and scalar. |
| $h_+v^m$, $m\equiv-1\bmod p^2$ | Takes the Frobenius of the sparse $h_-$ lift and adds the shifted short correction; checks its full coboundary through $p^2+1$. |
| $g_+v^m$, $m\not\equiv-1\bmod p$ | Applies the twisted two-cochain differential to the Witt carry and measures the $\rho$ residual. |
| $g_-v^{rp}$, $r\not\equiv-1\bmod p$ | Evaluates the explicit §4 medium witness on three independent group inputs, including its two highest correction terms. |

For example, `5 h+ 5` computes $d_8(h_+v^5)=3v_1^8g_-v^4$. The printed
weights are in the order of `medium-directions` in `one-line.ct`; the input
is its ten candidate **functions**, not their coefficients or the expected
page. `7 h+ law` repeats the calculation for every eligible residue and
interpolates the measured scalars. The output `0, 2, 2` means
$2r+2r^2=r(r+1)/4$ over $\mathbb F_7$. This is a fixed-prime result, not
extrapolation to untested primes.

**What “symbolic coboundary” guarantees.** In `cobar.ct`, each group argument
has independent variables $b,t,d$ ranging over $\mathbb F_{p^2}$.
Setting $c=bb^p/2+t-t^p$ covers precisely the allowed $c+c^p=bb^p$.
The group product includes the Witt carry in $d$; the action uses the
§1.6 jet through $x^{2p-1}$. Sparse polynomials over $\mathbb F_p$ reduce
by $X^{p^2}=X$ for each variable. Consequently equality checks every
allowed input tuple at once, not just a sample. The first cobar face is
twisted by the action; the other faces multiply adjacent group elements or
drop an endpoint. The search uses xmath's `impose-row` to refine an affine
space of correction weights in the caller's basis order. At the first
inconsistent degree it retries from the previous space with one new target
coordinate, then reconstructs the cochain and evaluates it again.

**What “Frobenius induction” guarantees.** `families.ct` classifies the
integer exponents, including which incoming differential truncates a tower.
For elastic outputs `transport.ct` starts from a checked seed and actually
subtracts the coboundary of the target correction in a fixed-width symbolic
window at each distinct residue needed. It checks that the resulting target
and page agree with the recurrence. For example `5 g- -6` takes two steps
from $g_-v^0$ to a differential on page 149 targeting $\rho v^{-31}$, up to
a nonzero scalar (the target also carries $v_1^{149}$). These are **not**
direct coboundaries of reconstructed arbitrarily long source lifts. They
use the paper's source-change identities and, on the top line, its
vanishing argument to choose the next coefficient of the parent. The two
cohomologous $\rho$ representatives are related using the cup correction
and regrouped Witt carry of Remark 23.

The identification of the special-fibre cohomology generators (Theorem 17)
and the Devinatz–Hopkins coordinate-change theorem are inputs. Non-membership in a
restricted correction space does not on its own prove nontrivial group
cohomology. The exterior determinant class $\zeta$ gives the usual copy
by the Leibniz rule; there is no separate search for it here.

### Coalton API

Use `pv:` (short for `peterson-vankoughnett`) for lifting, family queries,
certificates, and their result types. Lower-level cochain operations are
exported only by their defining modules, not re-exported through `pv:`.
Each `.ct` file owns a documented package named
`peterson-vankoughnett/<file-stem>` and uses local package nicknames for
dependencies. Short callbacks use Coalton's
`ƒ` shorthand: `ƒgh.(two:g-plus-class p g h)` means `(fn (g h) (two:g-plus-class p g h))`.
Each letter before the dot is one parameter; longer or destructuring callbacks use `fn`.
Tuple types, values, and patterns use `#[...]`.

`positive-calculation` returns `CochainChecked`, `ByInduction`, `IncomingFrom`
(with the cutoff page), or `PermanentTower`, wrapped in `Result NeedJet`.
`positive-route` is the cheaper family-rule query without cochain execution.
For a base case, `certify-seed` produces `Certificate(page, scalar, weights)`.
`replay-certificate` checks that certificate **without solving the linear
system**; a wrong page, scalar or correction does not verify.

```lisp
(in-package #:pv)
(coalton
  (let ((field (the (types:Proxy (ff:Fp ff:P5)) types:Proxy)))
    (do (cert <- (certify-seed field MediumPlusSeed 5))
        (replay-certificate field MediumPlusSeed 5 cert))))
;; Ok True
```

For other experiments use `peterson-vankoughnett/cobar:generic-one-boundary`,
`peterson-vankoughnett/cobar:generic-two-boundary`, or
`peterson-vankoughnett/witness-search:search-one` with a source, correction
basis, target and inclusive limit. `pv:witness-residual` takes proposed
weights and a limit and returns the first nonzero degree **and its coordinate
polynomial**, or a bounded zero result.
`peterson-vankoughnett/crystalline:crystalline-action` and
`peterson-vankoughnett/cobar:published-action` take the same prime-field proxy
and group digits; `pv:jet-coefficients` exposes just their known prefixes.
`search-one` distinguishes `WitnessFound`, `ZeroInWindow`, `OutsideTarget`
and an explicit `NeedJet`. Positive mode uses the Lubin–Tate action, not
the degree-zero translation comparison.

## Setup and build

Use SBCL with Coalton's ordinary ASDF dependencies available. `load.lisp` loads
Quicklisp from its standard location if installed. The dependency is the
[`stylewarning-numerics-library-redesign` branch of Coalton](https://github.com/coalton-lang/coalton/tree/stylewarning-numerics-library-redesign),
tested at [`803fe361`](https://github.com/coalton-lang/coalton/commit/803fe361fb79c27e55f9814f58ad8ef5608efed5).
Update older checkouts of that branch before loading: the engine uses its
low polynomial powers, coefficient maps, factor stripping, and affine solver.
Start a fresh Lisp so a different compiler hasn't already been loaded.

From this directory, the prepared checkout is `.deps\coalton`. For a fresh copy
of the project, either set `COALTON_HOME` to an existing checkout of the branch
or run:

```powershell
git clone --depth 1 --single-branch --branch stylewarning-numerics-library-redesign https://github.com/coalton-lang/coalton.git .deps\coalton
```

If this is a fresh Quicklisp installation, start SBCL with Quicklisp loaded
from this directory and install the **branch's** dependencies once:

```lisp
(push (truename (make-pathname :directory '(:relative ".deps" "coalton")))
      asdf:*central-registry*)
(ql:quickload "coalton/xmath")
(uiop:quit)
```

The examples above run directly from source. To run the source-level tests:

```powershell
sbcl --non-interactive --load .\load.lisp --eval "(asdf:test-system ':peterson-vankoughnett)"
```

### Build the release executable

From this directory, run `make` (or `make release`) with GNU Make and SBCL
on your path. The result is `build\pv.exe` on Windows, or `build/pv` on
Unix. The binary embeds the Lisp runtime and the compiled engine; it can
run outside the checkout without loading any source files. If the Windows
SBCL runtime uses `libzstd.dll`, the build copies that exact DLL beside
`pv.exe` for local use. This repository does not ship binaries or bundled
third-party licenses.

```powershell
make release
.\build\pv.exe --help
.\build\pv.exe 5 h+ 5
```

The build selects Coalton release mode **before** loading the compiler and
keeps its compiled files under `build/release-cache`, separate from normal
REPL builds. `make test` runs the release-mode suite and invokes the built
executable from outside the checkout. `make clean` removes the executable,
its staged runtime files, and the release cache, leaving `.deps` alone.

Set the `SBCL` make variable to select another SBCL. If GNU Make isn't on
your path, `sbcl --script build.lisp release` runs the same build.
Build on the target OS and architecture. The `sbcl --script run.lisp`
examples above also work with the built `pv` in place of the script.
