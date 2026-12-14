#' Linear algebra operations on matrices and subspaces
#'
#' @description
#' Functions for finding bases for linear subspaces, performing
#' operations on subspaces, constructing orthogonal projection
#' matrices, and investigating their properties.
#'
#' The functions are primarily intended for teaching and for
#' illustrating the linear algebra underlying statistical models.
#' The implementations emphasize simplicity and transparency
#' rather than numerical robustness and computational efficiency.
#' They are not intended for safety-critical applications.
#'
#' @param M,N Numeric or caracas symbolic matrices. When representing subspaces,
#'   their column spaces define the subspaces of interest.
#' @param ... Numeric or symbolic matrices with the same number of rows.
#' @param basis Character string specifying the representation
#'   of the returned basis:
#'   \describe{
#'     \item{\code{"orthonormal"}}{An orthonormal basis (default).}
#'     \item{\code{"rescale"}}{A rescaled orthogonal basis,
#'       typically easier to interpret.}
#'     \item{\code{"simplify"}}{A basis obtained using reduced
#'       row echelon form. The basis is not necessarily orthogonal.}
#'   }
#' @param orthogonal Logical. If TRUE, also require a projection
#'   matrix to be symmetric.
#' @param tol Numerical tolerance for numeric input; ignored for symbolic input.
#'
#' @details
#' Throughout, a linear subspace is represented by a matrix whose
#' columns span the subspace. The columns need not be linearly
#' independent.
#'
#' Numeric input is handled by the corresponding function in doBy.
#' If any input is symbolic, all matrices are converted to symbolic
#' matrices and the computation is performed in caracas. Symbolic
#' orthogonality uses the ordinary transpose and assumes real entries.
#' Symbolic calculations may require nonzero pivots or other generic
#' assumptions on the parameters.
#'
#' All basis functions return a matrix whose columns form a basis
#' for the corresponding subspace.
#'
#' \strong{Fundamental subspaces}
#'
#' \describe{
#'   \item{\code{basis_col_(M)}}{
#'     A basis for the column space of M.}
#'
#'   \item{\code{basis_row_(M)}}{
#'     A basis for the row space of M, represented by the columns
#'     of the returned matrix.}
#'
#'   \item{\code{basis_null_(M)}}{
#'     A basis for the null space of M, i.e. the vectors x
#'     satisfying Mx = 0.}
#'
#'   \item{\code{basis_left_null_(M)}}{
#'     A basis for the left null space of M, i.e. the vectors x
#'     satisfying t(M)x = 0.}
#'
#'   \item{\code{basis_orthcomp_(M)}}{
#'     A basis for the orthogonal complement of the column
#'     space of M. Equivalent to \code{basis_left_null_(M)}.}
#' }
#'
#' \strong{Operations on subspaces}
#'
#' Let U and V denote the column spaces of M and N,
#' respectively.
#'
#' \describe{
#'   \item{\code{basis_sum_(M, N)}}{
#'     A basis for the sum of U and V, i.e. the subspace
#'     consisting of all vectors u + v with u in U and v in V.
#'     More than two matrices may be supplied.}
#'
#'   \item{\code{basis_intersection_(M, N)}}{
#'     A basis for the intersection of U and V, i.e. the
#'     vectors belonging to both subspaces.}
#'
#'   \item{\code{basis_orthdiff_(M, N)}}{
#'     A basis for the orthogonal difference between U and V,
#'     i.e. the vectors in U that are orthogonal to V.
#'     If V is a subspace of U, this gives the orthogonal
#'     complement of V within U.}
#' }
#'
#' \strong{Representation of bases}
#'
#' A given subspace can be represented by infinitely many
#' different bases. An orthonormal basis is convenient for
#' computations but is not necessarily easy to interpret.
#'
#' \describe{
#'   \item{\code{basis_rescale_(M)}}{
#'     Rescale each nonzero column such that its first nonzero
#'     entry is one. Orthogonality, if present, is preserved
#'     up to numerical accuracy.}
#'
#'   \item{\code{basis_simplify_(M)}}{
#'     Obtain a simpler basis for the same column space using
#'     reduced row echelon form. Orthogonality is generally
#'     not preserved.}
#' }
#'
#' \strong{Projection matrices}
#'
#' \describe{
#'   \item{\code{projection_matrix_(M)}}{
#'     Construct the orthogonal projection matrix onto the
#'     column space of M.}
#'
#'   \item{\code{is_projection_matrix_(M)}}{
#'     Check whether M is idempotent and, if orthogonal = TRUE,
#'     also symmetric.}
#'
#'   \item{\code{are_commuting_(M, N)}}{
#'     Check whether M and N commute, i.e. whether MN = NM.}
#' }
#'
#' @return
#' The basis construction functions return a numeric or symbolic matrix whose columns
#' form a basis for the specified subspace.
#' The zero-dimensional subspace is represented by a matrix
#' with zero columns.
#'
#' \code{projection_matrix_()} returns a square numeric or symbolic matrix.
#'
#' \code{is_projection_matrix_()} and \code{are_commuting_()}
#' return TRUE, FALSE, or NA (if symbolic equality cannot be decided).
#'
#' \code{rref_()} returns the reduced row echelon form of M.
#' \code{MASS_Null_()} is a compatibility wrapper for the left null space.
#'
#' @seealso \code{\link{qr}}, \code{\link{qr.Q}},
#'   \code{\link{crossprod}}
#'
#' @name linear_algebra
#' @examples
#'
#' ## Fundamental subspaces
#' ## ---------------------
#'
#' M <- cbind(c(1, 1, 0, 0),
#'            c(0, 0, 1, 1),
#'            c(1, 1, 1, "x"))
#'
#' M_ <- as_sym(M)
#' 
#' basis_col_(M_)
#' basis_row_(M_)
#'
#' basis_col_(M_, basis = "rescale")
#' basis_col_(M_, basis = "simplify")
#'
#' ## The null space
#' N_ <- basis_null_(M_, basis = "simplify")
#' N_
#' M_ %*% N_
#'
#' ## The left null space
#' L_ <- basis_left_null_(M_, basis = "simplify")
#' L_
#' crossprod_(M_, L_)
#'
#' ## Orthogonal complement of the column space
#' basis_orthcomp_(M_, basis = "simplify")
#'
#' ## Dimensions of the four fundamental subspaces
#' c(column = ncol(basis_col_(M_)),
#'   row    = ncol(basis_row_(M_)),
#'   null   = ncol(basis_null_(M_)),
#'   left   = ncol(basis_left_null_(M_)))
#'
#'
#' 
#' ## Operations on subspaces
#' ## -----------------------
#'
#' MA <- cbind(c(1, 1, 0, 0), c(0, 0, 1, 1))
#' MB <- cbind(c(1, 0, 1, 0), c(0, 1, 0, 1))
#' M0 <- matrix(1, 4, 1)
#'
#' ## Sum of subspaces
#' basis_sum_(MA, MB)
#' basis_sum_(MA, MB, basis = "rescale")
#' basis_sum_(MA, MB, basis = "simplify")
#'
#' ## Intersection: the space of constant vectors
#' basis_intersection_(MA, MB, basis = "simplify")
#'
#' ## Orthogonal differences: the pure factor effects
#' basis_orthdiff_(MA, M0, basis = "rescale")
#' basis_orthdiff_(MB, M0, basis = "rescale")
#'
#' ## Orthogonal complement of the sum
#' MAB <- basis_sum_(MA, MB)
#' basis_orthcomp_(MAB, basis = "rescale")
#'
#' ## Dimension formula:
#' ## dim(U + V) = dim(U) + dim(V) - dim(U intersect V)
#'
#' ncol(basis_sum_(MA, MB))
#'
#' ncol(basis_col_(MA)) + ncol(basis_col_(MB)) -
#'     ncol(basis_intersection_(MA, MB))
#' ## Projection matrices
#' ## -------------------
#'
#' P0 <- projection_matrix_(M0)
#' PA <- projection_matrix_(MA)
#' PB <- projection_matrix_(MB)
#'
#' ## Symmetry and idempotency
#' is_projection_matrix_(PA)
#' is_projection_matrix_(PB)
#'
#' ## Commuting projections
#' are_commuting_(PA, PB)
#'
#' ## Projection onto the intersection
#' PA %*% PB
#' P0
#' is_projection_matrix_(PA %*% PB)
#'
#' ## Projection onto the sum
#' PAB <- PA + PB - PA %*% PB
#'
#' all.equal(PAB, projection_matrix_(basis_sum_(MA, MB)))
#'
#' ## Projection of a vector
#' y <- c(2, 4, 6, 8)
#'
#' fitted <- PA %*% y
#' residual <- y - fitted
#'
#' fitted
#' residual
#'
#' ## Fitted values and residuals are orthogonal
#' crossprod(fitted, residual)
#' ## Non-commuting projections
#' ## -------------------------
#'
#' M <- matrix(c(1, 0), 2, 1)
#' N <- matrix(c(1, 1), 2, 1)
#'
#' P <- projection_matrix_(M)
#' Q <- projection_matrix_(N)
#'
#' P
#' Q
#'
#' are_commuting_(P, Q)
#'
#' P %*% Q
#' Q %*% P
#'
#' is_projection_matrix_(P %*% Q)
#' is_projection_matrix_(P - Q)
#' ## Orthogonal decomposition
#' ## ------------------------
#'
#' H0 <- P0
#' HA <- PA - P0
#' HB <- PB - P0
#' HE <- diag(4) - H0 - HA - HB
#'
#' H <- list(mean = H0, A = HA, B = HB, AB = HE)
#'
#' ## All are orthogonal projection matrices
#' sapply(H, is_projection_matrix_)
#'
#' ## The projections sum to the identity matrix
#' Reduce("+", H)
#'
#' ## Degrees of freedom
#' sapply(H, function(P) sum(diag(P)))
#'
#' ## Sums of squares
#' y <- c(2, 4, 7, 8)
#'
#' SS <- sapply(H, function(P) {
#'     drop(crossprod(y, P %*% y))
#' })
#'
#' SS
#' sum(SS)
#' sum(y^2)
#'
#' ## Corrected total sum of squares
#' sum(SS[-1])
#' sum((y - mean(y))^2)
#'
#' ## Symbolic computations (require SymPy)
#' if (has_sympy()) {
#'   A <- as_sym(MA)
#'   B <- as_sym(MB)
#'   C <- as_sym(M0)
#'   basis_col_(A, basis = "orthonormal")
#'   basis_null_(t(A), basis = "simplify")
#'   basis_sum_(A, MB, basis = "simplify")
#'   basis_intersection_(A, B, basis = "simplify")
#'   basis_orthdiff_(A, C, basis = "rescale")
#'   basis_orthcomp_(basis_sum_(A, B), basis = "simplify")
#'   rref_(A)
#'   PA <- projection_matrix_(A)
#'   PB <- projection_matrix_(B)
#'   P0 <- projection_matrix_(C)
#'   are_commuting_(PA, PB)
#'   is_projection_matrix_(PA %*% PB)
#'   simplify(PA %*% PB - P0)
#'   HA <- PA - P0
#'   y <- as_sym(matrix(c(2, 4, 7, 8), 4, 1))
#'   simplify(t(y) %*% HA %*% y)
#' }
NULL

## Internal helpers ---------------------------------------------------------

la_type <- function(M) {
    if (is.matrix(M) && is.numeric(M)) return("numeric")
    if (inherits(M, "caracas_symbol") && symbol_is_matrix(M))
        return("symbolic")
    stop("Input must be a numeric or caracas symbolic matrix", call. = FALSE)
}

la_common_type <- function(...) {
    types <- vapply(list(...), la_type, character(1))
    if (any(types == "symbolic")) "symbolic" else "numeric"
}

la_as_sym <- function(M) {
    if (la_type(M) == "symbolic") return(M)
    if (any(!is.finite(M))) stop("Matrix must contain finite values", call. = FALSE)
    if (any(dim(M) == 0L)) return(la_zeros(nrow(M), ncol(M)))
    as_sym(M)
}

la_zeros <- function(nr, nc) {
    construct_symbol_from_pyobj(get_sympy()$zeros(as.integer(nr), as.integer(nc)))
}

la_check_rows <- function(M, N) {
    if (nrow(M) != nrow(N))
        stop("M and N must have the same number of rows", call. = FALSE)
}

la_cbind <- function(xs) {
    nr <- nrow(xs[[1L]])
    if (any(vapply(xs, nrow, integer(1)) != nr))
        stop("Matrices must have the same number of rows", call. = FALSE)
    xs <- Filter(function(x) ncol(x) > 0L, xs)
    if (!length(xs)) return(la_zeros(nr, 0L))
    if (length(xs) == 1L) return(xs[[1L]])
    do.call(cbind, xs)
}

la_raw_basis <- function(M, null = FALSE) {
    nr <- if (null) ncol(M) else nrow(M)
    if (nrow(M) == 0L || ncol(M) == 0L) {
        if (null && nr > 0L) return(la_as_sym(diag(nr)))
        return(la_zeros(nr, 0L))
    }
    xs <- if (null) nullspace(M, matrix = FALSE) else columnspace(M, matrix = FALSE)
    if (!length(xs)) return(la_zeros(nr, 0L))
    la_cbind(xs)
}


## HELPERS from 2025


columnspace <- function(x, matrix=TRUE) {
    out <- do_la(x, "columnspace")
    if (matrix)
        return(do.call(cbind, out))
    else 
        return(out)
}

#' @rdname linalg
#' @export
nullspace <- function(x, matrix=TRUE) {
    out <- do_la(x, "nullspace")
    if (matrix)
        return(do.call(cbind, out))
    else 
        return(out)
}

#' @rdname linalg
#' @export
rowspace <- function(x, matrix=TRUE) {
    columnspace(t(x), matrix=matrix)
}




## Exact symbolic zero test: TRUE, FALSE or NA.
la_is_zero <- function(M) {
    if (any(dim(M) == 0L)) return(TRUE)
    obj <- simplify(M)$pyobj
    ans <- reticulate::py_to_r(obj$is_zero_matrix)
    if (is.null(ans)) NA else as.logical(ans)
}

## Modified Gram-Schmidt using the real bilinear inner product.
## B must have independent columns.
la_orthogonalize <- function(B, normalize = TRUE) {
    if (ncol(B) == 0L) return(B)

    out <- vector("list", ncol(B))

    for (j in seq_len(ncol(B))) {
        v <- B[, j, drop = FALSE]

        for (i in seq_len(j - 1L)) {
            u <- out[[i]]
            a <- as_vec(t(u) %*% v)[1L]
            b <- as_vec(t(u) %*% u)[1L]
            v <- simplify(v - u * (a / b))
        }

        if (normalize) {
            norm_squared <- as_vec(t(v) %*% v)[1L]
            v <- simplify(v / sqrt(norm_squared))
        }

        out[[j]] <- v
    }

    la_cbind(out)
}


la_format_basis <- function(B, basis) {
    ##print(B)
 #   if (ncol(B) == 0L) return(B)

if (inherits(B, "caracas_symbol")) {
    shape <- reticulate::py_to_r(B$pyobj$shape)
    if (as.integer(shape[[2L]]) == 0L)
        return(B)
} else if (ncol(B) == 0L) {
    return(B)
}

    switch(basis,
           orthonormal = la_orthogonalize(B),
           rescale = basis_rescale_(la_orthogonalize(B, normalize = FALSE)),
           simplify = basis_simplify_(B))
}





## Fundamental subspaces ----------------------------------------------------

#' @rdname linear_algebra
#' @export
basis_col_ <- function(M, basis = c("orthonormal", "rescale", "simplify")) {
    basis <- match.arg(basis)
    if (la_type(M) == "numeric")
        return(doBy::basis_col(M, basis = basis))
    la_format_basis(la_raw_basis(M), basis)
}

#' @rdname linear_algebra
#' @export
basis_row_ <- function(M, basis = c("orthonormal", "rescale", "simplify")) {
    basis <- match.arg(basis)
    if (la_type(M) == "numeric")
        return(doBy::basis_row(M, basis = basis))
    basis_col_(t(M), basis = basis)
}

#' @rdname linear_algebra
#' @export
basis_orthcomp_ <- function(M, basis = c("orthonormal", "rescale", "simplify")) {
    basis <- match.arg(basis)
    if (la_type(M) == "numeric")
        return(doBy::basis_orthcomp(M, basis = basis))
    basis_null_(t(M), basis = basis)
}

#' @rdname linear_algebra
#' @export
basis_null_ <- function(M, basis = c("orthonormal", "rescale", "simplify")) {
    basis <- match.arg(basis)
    if (la_type(M) == "numeric")
        return(doBy::basis_null(M, basis = basis))
    la_format_basis(la_raw_basis(M, null = TRUE), basis)
}

#' @rdname linear_algebra
#' @export
basis_left_null_ <- function(M, basis = c("orthonormal", "rescale", "simplify")) {
    basis <- match.arg(basis)
    if (la_type(M) == "numeric")
        return(doBy::basis_left_null(M, basis = basis))
    basis_orthcomp_(M, basis = basis)
}

## Operations on subspaces --------------------------------------------------

#' @rdname linear_algebra
#' @export
basis_intersection_ <- function(M, N,
                               basis = c("orthonormal", "rescale", "simplify")) {
    basis <- match.arg(basis)
    type <- la_common_type(M, N)
    la_check_rows(M, N)
    if (type == "numeric")
        return(doBy::basis_intersection(M, N, basis = basis))
    M <- la_as_sym(M); N <- la_as_sym(N)
    A <- la_cbind(list(la_raw_basis(t(M), null = TRUE),
                       la_raw_basis(t(N), null = TRUE)))
    basis_orthcomp_(A, basis = basis)
}

#' @rdname linear_algebra
#' @export
basis_sum_ <- function(..., basis = c("orthonormal", "rescale", "simplify")) {
    basis <- match.arg(basis)
    args <- list(...)
    if (!length(args)) stop("Supply at least one matrix", call. = FALSE)
    type <- do.call(la_common_type, args)
    for (M in args) la_check_rows(args[[1L]], M)
    if (type == "numeric")
        return(doBy::basis_sum(..., basis = basis))
    basis_col_(la_cbind(lapply(args, la_as_sym)), basis = basis)
}

#' @rdname linear_algebra
#' @export
basis_orthdiff_ <- function(M, N,
                           basis = c("orthonormal", "rescale", "simplify")) {
    basis <- match.arg(basis)
    type <- la_common_type(M, N)
    la_check_rows(M, N)
    if (type == "numeric")
        return(doBy::basis_orthdiff(M, N, basis = basis))
    M <- la_as_sym(M); N <- la_as_sym(N)
    A <- la_cbind(list(la_raw_basis(t(M), null = TRUE), N))
    basis_orthcomp_(A, basis = basis)
}

## Representation of bases --------------------------------------------------

#' @rdname linear_algebra
#' @export
basis_simplify_ <- function(M, tol = 1e-10) {
    if (la_type(M) == "numeric")
        return(doBy::basis_simplify(M, tol = tol))
    if (any(dim(M) == 0L)) return(la_zeros(nrow(M), 0L))
    R <- rref_(t(M))
    ## Nonzero rows of the RREF form an independent basis.
    keep <- vapply(seq_len(nrow(R)), function(i) {
        !isTRUE(la_is_zero(R[i, , drop = FALSE]))
    }, logical(1))
    if (!any(keep)) return(la_zeros(nrow(M), 0L))
    t(R[which(keep), , drop = FALSE])
}

#' @rdname linear_algebra
#' @export
basis_rescale_ <- function(M, tol = 1e-10) {
    if (la_type(M) == "numeric")
        return(doBy::basis_rescale(M, tol = tol))
    if (any(dim(M) == 0L)) return(M)
    cols <- lapply(seq_len(ncol(M)), function(j) {
        v <- M[, j, drop = FALSE]
        for (i in seq_len(nrow(M))) {
            vi <- v[i, , drop = FALSE]
            if (!isTRUE(la_is_zero(vi)))
                return(simplify(v / as_vec(vi)[1]))
                ## return(simplify(v / unbracket(vi)))
        }
        v
    })
    la_cbind(cols)
}

## Projection matrices ------------------------------------------------------

#' @rdname linear_algebra
#' @export
projection_matrix_ <- function(M) {
    if (la_type(M) == "numeric")
        return(doBy::projection_matrix(M))
    B <- la_raw_basis(M)
    if (ncol(B) == 0L) return(la_zeros(nrow(M), nrow(M)))
    Bt <- t(B)
    simplify(B %*% inv(Bt %*% B) %*% Bt)
}

#' @rdname linear_algebra
#' @export
is_projection_matrix_ <- function(M, orthogonal = TRUE,
                                  tol = sqrt(.Machine$double.eps)) {
    if (la_type(M) == "numeric")
        return(doBy::is_projection_matrix(M, orthogonal = orthogonal, tol = tol))
    if (nrow(M) != ncol(M)) return(FALSE)
    if (nrow(M) == 0L) return(TRUE)
    idem <- la_is_zero(M %*% M - M)
    if (!orthogonal) return(idem)
    idem & la_is_zero(M - t(M))
}

#' @rdname linear_algebra
#' @export
are_commuting_ <- function(M, N, tol = sqrt(.Machine$double.eps)) {
    type <- la_common_type(M, N)
    if (type == "numeric")
        return(doBy::are_commuting(M, N, tol = tol))
    if (nrow(M) != ncol(M) || nrow(N) != ncol(N))
        stop("Matrices must be square", call. = FALSE)
    if (nrow(M) != nrow(N))
        stop("M and N must have the same dimensions", call. = FALSE)
    if (nrow(M) == 0L) return(TRUE)
    M <- la_as_sym(M); N <- la_as_sym(N)
    la_is_zero(M %*% N - N %*% M)
}


## ---------------------------------------------------------

Mv <- function(x, entry="v") {
    if (is_sym(x) && symbol_is_matrix(x)) {
        b <- vector_sym(ncol(x), entry=entry)
        return(x %*% b)        
    }
    if (is.numeric(x)) {
        return(vector_sym(x, entry=entry))        
    }
}
## should be poly???
matrix_sym_power <- function(nrow, pow, entry="v") {
    v <- paste(entry, 1:nrow, sep="")
    w <- lapply(v, function(v_){paste0(v_, "^", pow, sep="")})
    x <- do.call(rbind, w)
    B <- matrix_(x, nrow=length(v))
    B
}

intersectionspace <- function(U, V){
    A <- cbind(U, -V)
    N <- A |> nullspace()
    S1 <- N[1:ncol(U),]
    W = U %*% S1

    aa <- colSums_(W^2) |> as_character()
    bb <- c(aa != 0)
    if (any(bb)) {
        W[, which(bb)]
    } else {
        NULL
    }
}


orthogonalcomplement <- function(L2, L1=NULL){
    NS <- nullspace(t(L2))
    if (is.null(L1))
        return(NS)
    else {
        return(intersectionspace(NS, L1))
    }
}






## Reduced row echelon form -------------------------------------------------

#' @rdname linear_algebra
#' @export
rref_ <- function(M) {
    if (la_type(M) == "numeric") return(doBy::rref(M))
    if (any(dim(M) == 0L)) return(M)
    do_la(M, "rref")$mat
}

## Compatibility with the doBy reference function ---------------------------

#' @rdname linear_algebra
#' @export
MASS_Null_ <- function(M) {
    if (la_type(M) == "numeric") return(doBy::MASS_Null(M))
    basis_left_null_(M)
}
