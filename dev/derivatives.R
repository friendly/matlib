# derivatives.R -- prototype: symbolic matrix/vector derivatives for matlib via caracas
#
# Status: DEV SKETCH (2026-12-13). Not part of the package. See derivatives.md.
#
# Two routes:
#   1. Element-wise (caracas): write x, A, X out with explicit elements, differentiate,
#      then compare with the textbook matrix formula. Always correct; shows *why*.
#   2. Abstract (SymPy MatrixSymbol, via caracas::get_sympy()): returns matrix-form
#      answers such as A*x + A.T*x. Compact, but has gaps / wrong answers (log det).
#
# Requirements: caracas (>= 2.1.1) and Python SymPy. The lightest way to get SymPy:
#   reticulate::py_require("sympy")   # before library(caracas); uses reticulate's uv env
# (caracas::install_sympy() also works but builds a separate conda/virtualenv.)
#
# NOTE: matlib::inv() masks caracas::inv(). Always call caracas::inv() on symbols.

reticulate::py_require("sympy")
suppressPackageStartupMessages({
  library(caracas)
  library(matlib)
})

# ---------------------------------------------------------------------------
# helpers
# ---------------------------------------------------------------------------

# dimensions of a caracas symbol
sym_dim <- function(x) dim(as_character_matrix(x))

# turn a 1x1 caracas matrix into a scalar symbol (hessian() needs an atomic expr)
sym_scalar <- function(f) {
  d <- sym_dim(f)
  if (!is.null(d) && all(d == 1)) f[1, 1] else f
}

#' Gradient of a scalar function f with respect to a vector x, as a column vector
#'   (denominator layout: same shape as x).
#'   Gotcha: der() on a 1x1 matrix returns a column, but der() on a scalar returns
#'   a 1 x n row. Reshaping to the dims of x makes the result predictable.
grad_sym <- function(f, x) {
  d <- sym_dim(x)
  g <- as_character_matrix(der(sym_scalar(f), x))
  as_sym(matrix(g, nrow = d[1], ncol = d[2]))
}

#' Hessian of a scalar function f with respect to vector x
hess_sym <- function(f, x) {
  hessian(sym_scalar(f), x)
}

#' Derivative of a scalar f with respect to a matrix X, returned with the shape of X.
#'   caracas::der() returns the partials as a flat vector in column-major order
#'   (verified: der(det(A), A) for 2x2 A gives a22, -a12, -a21, a11 = d/da11, d/da21, d/da12, d/da22).
der_mat <- function(f, X) {
  d  <- sym_dim(X)
  g  <- as_character_matrix(der(sym_scalar(f), X))
  as_sym(matrix(g, nrow = d[1], ncol = d[2]))
}

#' Check a matrix-calculus identity element-wise: is lhs - rhs identically zero?
check_identity <- function(lhs, rhs) {
  diff <- simplify(lhs - rhs)
  all(as_character_matrix(diff) == "0")
}

#' Abstract (matrix-form) derivative via SymPy MatrixSymbol.
#'   expr_fun: function(sp, syms) returning a SymPy matrix expression
#'   wrt:      name of the symbol in syms to differentiate with respect to
#'   Returns list(text, latex). Beware: SymPy's abstract matrix calculus is incomplete;
#'   d log det(X)/dX returns 0 (WRONG) and d det(X)/dX is left unevaluated.
#'   Layout: SymPy uses denominator layout, e.g. d(Ax)/dx = A^T, whereas
#'   caracas::jacobian(A %*% x, x) returns A (numerator layout).
mat_deriv_abstract <- function(expr_fun, wrt, dims = list()) {
  sp <- get_sympy()
  n  <- sp$Symbol("n", integer = TRUE)
  p  <- sp$Symbol("p", integer = TRUE)
  mk <- function(name, d) {
    d <- lapply(d, function(z) if (identical(z, "n")) n else if (identical(z, "p")) p else as.integer(z))
    sp$MatrixSymbol(name, d[[1]], d[[2]])
  }
  syms <- Map(mk, names(dims), dims)
  e    <- expr_fun(sp, syms)
  res  <- sp$diff(e, syms[[wrt]])
  list(expr  = reticulate::py_str(e),
       deriv = reticulate::py_str(res),
       latex = sp$latex(res))
}

# ---------------------------------------------------------------------------
# examples
# ---------------------------------------------------------------------------
if (FALSE) {   # run interactively; `source()` defines the helpers only

  ## 1. Quadratic form: d(x'Ax)/dx = (A + A')x ; Hessian = A + A'
  x <- vector_sym(3, "x")
  A <- matrix_sym(3, 3, "a")
  q <- t(x) %*% A %*% x
  g <- grad_sym(q, x)
  g
  check_identity(g, (A + t(A)) %*% x)          # TRUE
  H <- hess_sym(q, x)
  check_identity(H, A + t(A))                  # TRUE

  # symmetric A: gradient is 2Sx
  S <- matrix_sym_symmetric(3, "s")
  check_identity(grad_sym(t(x) %*% S %*% x, x), 2 * S %*% x)   # TRUE

  ## 2. Linear map: Jacobian of Ax is A
  check_identity(jacobian(A %*% x, x), A)      # TRUE (numerator layout)

  ## 3. Least squares: d/db (y - Xb)'(y - Xb) = -2 X'(y - Xb)  -> normal equations
  X <- matrix_sym(4, 2, "x"); b <- vector_sym(2, "b"); y <- vector_sym(4, "y")
  e <- y - X %*% b
  g <- grad_sym(t(e) %*% e, b)
  check_identity(g, -2 * t(X) %*% e)           # TRUE

  ## 4. Scalar functions of a matrix
  A2 <- matrix_sym(2, 2, "a")
  der_mat(det(A2), A2)                          # cofactor matrix = det(A) * t(A^-1)
  check_identity(der_mat(det(A2), A2), det(A2) * t(caracas::inv(A2)))   # TRUE
  check_identity(der_mat(log(det(A2)), A2), t(caracas::inv(A2)))        # TRUE
  check_identity(der_mat(trace_(A2), A2), diag_(1, 2))                  # d tr(A)/dA = I

  ## 5. LaTeX for display (pair with matlib::Eqn / latexMatrix in a vignette)
  tex(g)
  tex(H)

  ## 6. Abstract matrix-form answers via SymPy MatrixSymbol
  mat_deriv_abstract(function(sp, s) s$x$T * s$A * s$x, "x",
                     dims = list(x = list("n", 1), A = list("n", "n")))
  #   deriv: A*x + A.T*x
  mat_deriv_abstract(function(sp, s) sp$Trace(s$A * s$X), "X",
                     dims = list(A = list("n", "n"), X = list("n", "n")))
  #   deriv: A.T
  mat_deriv_abstract(function(sp, s) { e <- s$y - s$X * s$b; e$T * e }, "b",
                     dims = list(y = list("n", 1), X = list("n", "p"), b = list("p", 1)))
  #   deriv: -2*X.T*(-X*b + y)
  mat_deriv_abstract(function(sp, s) sp$log(sp$det(s$X)), "X",
                     dims = list(X = list("n", "n")))
  #   deriv: 0   <-- WRONG: should be X^{-T}. Don't trust the abstract route blindly.
}
