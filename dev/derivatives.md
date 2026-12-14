# Symbolic matrix/vector derivatives for matlib — notes

*2026-12-13. Companion to [derivatives.R](derivatives.R) (prototype; all examples run and verified).*

## Question

Is there an R package for symbolic matrix/vector derivatives that could support matlib —
e.g. showing that ∂(x'Ax)/∂x = (A + A')x, or deriving the normal equations?

## Short answer

No R package does true *matrix calculus* (derivatives in matrix form w.r.t. a whole matrix
symbol). **caracas** (R interface to Python's SymPy) comes closest and is the best fit:

- **Element-wise route** (caracas proper): build x, A, X with explicit elements
  (`vector_sym()`, `matrix_sym()`, `matrix_sym_symmetric()`), differentiate with
  `der()`, `jacobian()`, `hessian()`, then *verify* the textbook formula by checking that
  the difference simplifies to 0. Always correct, and pedagogically it shows *why* the formula holds.
- **Abstract route** (SymPy `MatrixSymbol`, reachable via `caracas::get_sympy()`): returns
  matrix-form answers like `A*x + A.T*x`, with LaTeX. Compact, but incomplete and in one case wrong.

Other candidates (not tested): **Ryacas** (yacas CAS; works but clumsier), **calculus**
(pure R, string-based symbolic arrays, no Python), **Deriv** / base `D()` (scalars only).

## Setup tested

- R 4.6.2, caracas 2.1.1, SymPy 1.14.0, reticulate 1.47.0, matlib 1.0.1.
- SymPy was **not** on the system Python (3.15). Easiest fix:
  `reticulate::py_require("sympy")` *before* `library(caracas)` — reticulate downloads a
  cached uv Python env (3.13) with SymPy; nothing touches the system Python.
  `caracas::install_sympy()` is the documented alternative (builds a conda/virtualenv).
- For matlib, caracas would go in **Suggests**, and any vignette must skip gracefully
  when `caracas::has_sympy()` is FALSE (CRAN machines may lack Python).

## What caracas 2.1.1 does (verified)

| Task | Call | Result |
|---|---|---|
| gradient of x'Ax | `der(t(x) %*% A %*% x, x)` | correct, element-wise; = (A + A')x ✔ |
| symmetric S | `der(t(x) %*% S %*% x, x)` | = 2Sx ✔ |
| Jacobian of Ax | `jacobian(A %*% x, x)` | = A ✔ (numerator layout) |
| Hessian of x'Ax | `hessian(q[1,1], x)` or `der2(q, x)` | = A + A' ✔ |
| OLS gradient | `der(t(e) %*% e, b)` with e = y − Xb | = −2X'(y − Xb) ✔ |
| ∂ det(A)/∂A | `der(det(A), A)` | cofactor matrix ✔ (after reshaping, see gotchas) |
| ∂ log det(A)/∂A | `der(log(det(A)), A)` | = A⁻ᵀ ✔ |
| ∂ tr(A)/∂A | `der(trace_(A), A)` | = I ✔ |
| normal equations | `solve_lin(t(X) %*% X, t(X) %*% y)` | works but huge expressions even for 3×2 X |
| LaTeX | `tex(...)` | `\left[\begin{matrix} ... \end{matrix}\right]` |

Abstract SymPy `MatrixSymbol` route (n × n symbolic dims):

| Expression | d/d(·) | SymPy result | OK? |
|---|---|---|---|
| x'Ax | x | `A*x + A.T*x` | ✔ |
| (y − Xb)'(y − Xb) | b | `-2*X.T*(-X*b + y)` | ✔ |
| tr(AX) | X | `A.T` | ✔ |
| tr(X'AX) | X | `A*X + A.T*X` | ✔ |
| tr(X⁻¹A) | X | `-X.T**(-1)*A.T*X.T**(-1)` | ✔ |
| d²(x'Ax)/dx² | x | `A + A.T` | ✔ |
| Ax | x | `A.T` | ✔ but **denominator layout** |
| det(X) | X | `Derivative(Determinant(X), X)` (unevaluated) | ✘ |
| log det(X) | X | `0` | ✘ **wrong** (should be X⁻ᵀ) |

## Gotchas found

1. **`matlib::inv()` masks `caracas::inv()`** when both are attached; `inv(A_sym)` then fails
   with "X must be a square numeric matrix". Use `caracas::inv()`. Worth fixing if caracas
   becomes a Suggests — e.g. make `matlib::inv()` dispatch on `caracas_symbol`, or document it.
2. **`der()` shape depends on the input**: `der(<1×1 matrix>, x)` returns a column, but
   `der(<scalar>, x)` returns a 1 × n row. `grad_sym()` in the prototype reshapes to dim(x).
3. **`der(scalar, matrix)` returns a flat vector**, in column-major order (∂/∂a11, ∂/∂a21, ∂/∂a12, …).
   `der_mat()` reshapes it to dim(X).
4. **`hessian()` needs an atomic expression**: `x' A x` is a 1×1 matrix, so pass `q[1,1]`.
5. **Layout conventions differ**: `jacobian(A %*% x, x)` gives A (numerator layout); SymPy
   abstract `diff(A*x, x)` gives A' (denominator layout). A teaching tool must pick one and say so.
6. **Abstract route can be silently wrong** (log det → 0). Don't present its output without
   an element-wise cross-check.

## Prototype functions (derivatives.R)

- `grad_sym(f, x)` — gradient of scalar f w.r.t. vector x, shaped like x.
- `hess_sym(f, x)` — Hessian, handling the 1×1-matrix case.
- `der_mat(f, X)` — ∂f/∂X for scalar f, shaped like X.
- `check_identity(lhs, rhs)` — TRUE iff `simplify(lhs - rhs)` is identically zero
  (verified it returns FALSE for the wrong identity ∂(x'Ax)/∂x = 2Ax with non-symmetric A).
- `mat_deriv_abstract(expr_fun, wrt, dims)` — matrix-form derivative via SymPy MatrixSymbol;
  returns text and LaTeX. Experimental, see gotcha 6.

## Possible directions for matlib

1. **Vignette "Matrix calculus by example"** (lowest cost, highest value): for each identity
   (quadratic form, linear map, OLS / normal equations, det, log det, trace), show the
   element-wise result for a small case, the textbook formula, and `check_identity()` = TRUE,
   typeset with `tex()` + matlib's `Eqn()` / `latexMatrix()`.
2. **Small exported helpers** (`grad_sym`, `hess_sym`, `der_mat`, `check_identity`),
   caracas in Suggests, each guarded by `requireNamespace("caracas")` + `has_sympy()`.
3. **Bridge to matlib's LaTeX tools**: convert caracas results (`as_character_matrix()`)
   into `latexMatrix()` objects so they print with matlib's bracket/size conventions.
4. Leave the abstract SymPy route out of the package for now; maybe show it in the
   vignette as a "compact form", always alongside an element-wise check.

## Open questions

- Does `latexMatrix()` accept a character matrix of LaTeX entries directly (i.e. can we
  feed it `tex()` per element)? Not tested.
- Expression bloat: normal equations for even a 3×2 X are unreadable; a vignette should
  use 2×2 or symmetric/diagonal special cases, or stop at the gradient.
- Is caracas already used anywhere in matlib's vignettes? (Not checked.)
