# Homework 1
# Group 1


# Task 3 ------------------------------------------------------------------

# Create a 5 x 3 matrix X with elements drawn randomly from the uniform 
# distribution on [0,1]

X <- matrix(runif(5*3), nrow = 5)

# (a)

# Straight-forward implementation
H_a <- X %*% solve(t(X) %*% X) %*% t(X)

# Taking into account the discussion from the lecture
H_b <- X %*% solve(crossprod(X), t(X))

# We can see the biggest difference between corresponding elements obtained
# from the two approaches
max(abs(H_a - H_b))

# We will use eigen() to compute the eigenvalues and eigenvectors
H_eigenvalues  <- eigen(H_b)$values
H_eigenvectors <- eigen(H_b)$vectors

# (b)

trace_H         <- sum(diag(H_b))
sum_eigenvalues <- sum(H_eigenvalues)

cat("Trace =", trace_H,
    "\nSum of eigenvalues =", sum_eigenvalues)

# We can see they are equal

# (c)

det_H <- det(H_b)
prod_eigenvalues <- prod(H_eigenvalues)

cat("det(H) =", det_H,
    "\nProd of eigenvalues =", prod_eigenvalues)

# We can see both are essentially 0

# (d)

# Verify H X = X, i.e. H x_j = 1 * x_j for every column
all.equal(H_b %*% X, X) 

# Show lambda_j = 1 for all j
colSums(H_b %*% X * X) / colSums(X * X)


# Task 4 ------------------------------------------------------------------

# Generate the Hilbert matrix
H <- 1 / (outer(1:6, 1:6,`+`) - 1)

# Eigendecomposition of H
H_eigenvalues  <- eigen(H)$values
H_eigenvectors <- eigen(H)$vectors

# Inverse of H and eigendecomposition
H_inv <- solve(H)
H_inv_eigenvalues <- eigen(H_inv)$values

# eigen() returns the values in descending order, hence
# reverse the order after taking the reciprocal 
all.equal(H_eigenvalues, rev(1 / H_inv_eigenvalues))


# Task 11 -----------------------------------------------------------------


