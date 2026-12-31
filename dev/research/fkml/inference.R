# Standalone finite-sample inference. See inference.md for coverage and scope.
.fkml_sample <- function(x) {
  if (!is.numeric(x) || !is.null(dim(x)) || length(x)<3 || any(!is.finite(x)) ||
      anyDuplicated(x) || !is.finite(diff(range(as.double(x)))))
    stop("Need at least three distinct, untied finite observations with finite span")
  sort(as.double(x))
}

.fkml_count <- function(x, low, high) {
  stopifnot(is.numeric(x), length(x)==1, is.finite(x), x==floor(x), x>=low, x<=high)
  as.integer(x)
}

.fkml_shapes <- function(a,b) {
  for (t in list(a,b))
    stopifnot(is.numeric(t), length(t)==1, is.finite(t), abs(t)<=1)
}

.fkml_power <- function(logp,t) {
  if (t==0) logp else expm1(t*logp)/t
}

# Test a specified pair with unrestricted location and scale. Sample only
# the required uniform order statistics via aggregated Dirichlet spacings.
fkml_shape_test <- function(x, a, b, B=999L) {
  x <- .fkml_sample(x)
  .fkml_shapes(a,b)
  B <- .fkml_count(B,39,1e6)
  n <- length(x)
  tail <- unique(pmax(1,round(n*c(0,.01,.05,.15,.30,.50))))
  ranks <- sort(unique(c(tail,n+1-tail)))
  k <- length(ranks)
  gaps <- matrix(rgamma((k+1)*B, diff(c(0,ranks,n+1))), nrow=k+1)
  left <- gaps[1:k,,drop=FALSE]
  right <- gaps[2:(k+1),,drop=FALSE]
  for (i in 2:k) left[i,] <- left[i,]+left[i-1,]
  for (i in (k-1):1) right[i,] <- right[i,]+right[i+1,]
  q <- .fkml_power(-log1p(right/left),a)-.fkml_power(-log1p(left/right),b)
  z <- log(cbind(diff(x[ranks]),diff(q)))
  if (any(!is.finite(z))) stop("Unresolved spacing in floating-point arithmetic")
  # Orthonormal log contrasts remove the common log-scale. Pooled
  # studentization treats all B+1 columns exchangeably.
  h <- contr.helmert(k-1)
  h <- sweep(h,2,sqrt(colSums(h^2)),"/")
  v <- crossprod(h,z)
  v <- v-rowMeans(v)
  cov <- tcrossprod(v)/B
  score <- colSums(v*solve(cov,v))
  list(a=a,b=b,B=B,ranks=ranks,statistic=score[1],
       p.value=sum(score>=score[1])/(B+1))
}

# Equal-tailed simultaneous order bands. The ranks depend only on n.
fkml_band <- function(x, level=.95) {
  x <- .fkml_sample(x)
  stopifnot(is.numeric(level), length(level)==1, is.finite(level), level>0, level<1)
  n <- length(x)
  i <- unique(round(seq(1,n,length.out=min(n,25))))
  delta <- (1-level)/(2*length(i))
  lo <- qbeta(delta,i,n+1-i)
  hi <- qbeta(delta,i,n+1-i,lower.tail=FALSE)
  if (any(lo<=0 | hi>=1)) stop("Unresolved beta quantiles")
  list(n=n, level=level, ranks=i, x=x[i], lo=lo, hi=hi)
}

# For this shape pair, profile both nuisance coordinates analytically.
# With sigma supplied, return its location slice, optionally testing mu.
fkml_slice <- function(band, a, b, sigma=NULL, mu=NULL) {
  .fkml_shapes(a,b)
  q <- function(p) .fkml_power(log(p),a)-.fkml_power(log1p(-p),b)
  l <- q(band$lo)
  u <- q(band$hi)
  dx <- outer(band$x,band$x,"-")
  width <- outer(u,l,"-")
  lower <- max(dx[dx>0]/width[dx>0])
  upper <- min(c(Inf,dx[width<0]/width[width<0]))
  if (!is.finite(lower) || lower<=0 || upper<=0) stop("Unresolved scale bounds")
  out <- list(accepted=lower<=upper, sigma=c(lower=lower,upper=upper))
  if (is.null(sigma)) {
    if (!is.null(mu)) stop("Supply sigma for a location slice")
    return(out)
  }
  stopifnot(is.numeric(sigma), length(sigma)==1, is.finite(sigma), sigma>0)
  low <- max(band$x-sigma*u)
  high <- min(band$x-sigma*l)
  if (!is.finite(low) || !is.finite(high)) stop("Unresolved location interval")
  out$mu <- c(lower=low,upper=high)
  out$accepted <- low<=high
  if (!is.null(mu)) {
    stopifnot(is.numeric(mu), length(mu)==1, is.finite(mu))
    out$accepted <- low<=mu && mu<=high
  }
  out
}

# Enclose the continuous projection. Both scale bounds are nondecreasing
# in both shapes. Test each closed cell using opposite vertices.
fkml_region <- function(band, divisions=64L) {
  m <- .fkml_count(divisions,1,512)
  g <- seq(-1,1,length.out=m+1)
  powers <- function(p, reverse=FALSE) {
    z <- if (reverse) log1p(-p) else log(p)
    vapply(g,function(t) .fkml_power(z,t),numeric(length(p)))
  }
  l <- powers(band$lo)
  u <- powers(band$hi)
  rl <- powers(band$hi,TRUE)
  ru <- powers(band$lo,TRUE)
  lower <- matrix(0,m+1,m+1)
  upper <- matrix(Inf,m+1,m+1)
  for (j in 2:length(band$x)) for (i in seq_len(j-1)) {
    dx <- band$x[j]-band$x[i]
    wide <- outer(u[j,]-l[i,],ru[i,]-rl[j,],"+")
    lower <- pmax(lower,dx/wide)
    if (band$lo[j]>band$hi[i]) {
      narrow <- outer(l[j,]-u[i,],rl[i,]-ru[j,],"+")
      upper <- pmin(upper,dx/narrow)
    }
  }
  if (any(!is.finite(lower)) || any(lower<=0) || any(upper<=0)) stop("Unresolved scale bounds")
  ix <- seq_len(m)
  keep <- which(lower[ix,ix,drop=FALSE]<=upper[ix+1,ix+1,drop=FALSE],arr.ind=TRUE)
  i <- keep[,1]
  j <- keep[,2]
  cells <- data.frame(a.lo=g[i],a.hi=g[i+1],b.lo=g[j],b.hi=g[j+1],
                      sigma.lo=lower[keep],sigma.hi=upper[keep+1])
  # Bound each physical center directly from the order bands. Quantile
  # increments have a fixed sign and are monotone on the entire cell.
  center <- function(median) {
    base <- if (median) powers(.5) else rep(0,m+1)
    low <- rep(-Inf,length(i))
    high <- rep(Inf,length(i))
    for (r in seq_along(band$x)) {
      if (median) {
        lo.index <- as.integer(band$lo[r]>.5)
        hi.index <- as.integer(band$hi[r]>.5)
        qlo <- (l[r,i+lo.index]-base[i+lo.index])-(ru[r,j+lo.index]-base[j+lo.index])
        qhi <- (u[r,i+1-hi.index]-base[i+1-hi.index])-(rl[r,j+1-hi.index]-base[j+1-hi.index])
      } else {
        qlo <- l[r,i]-ru[r,j+1]
        qhi <- u[r,i+1]-rl[r,j]
      }
      low <- pmax(low,band$x[r]-qhi*ifelse(qhi>0,cells$sigma.hi,cells$sigma.lo))
      high <- pmin(high,band$x[r]-qlo*ifelse(qlo<0,cells$sigma.hi,cells$sigma.lo))
    }
    cbind(low,high)
  }
  mu <- center(FALSE)
  med <- center(TRUE)
  span <- powers(.75)-powers(.25)
  hull <- function(lo,hi) if (length(lo)) c(min(lo),max(hi)) else c(NA_real_,NA_real_)
  bounds <- rbind(a=hull(cells$a.lo,cells$a.hi),b=hull(cells$b.lo,cells$b.hi),
                  sigma=hull(cells$sigma.lo,cells$sigma.hi),
                  mu=hull(mu[,1],mu[,2]),median=hull(med[,1],med[,2]),
                  iqr=hull(cells$sigma.lo*(span[i+1]+span[j+1]),
                           cells$sigma.hi*(span[i]+span[j])))
  colnames(bounds) <- c("lower","upper")
  list(level=band$level,cells=cells,bounds=bounds,empty=!nrow(cells),
       reject.symmetry=!any(abs(i-j)<=1))
}
