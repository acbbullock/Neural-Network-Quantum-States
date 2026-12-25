#######################################################################################################################
##  Draws the README's figures from the data in ./data, in a light and a dark version, with base R and no packages.
##  Run from the repository root:  Rscript data_visualization.R
##
##  Every energy is compared with the exact ground-state energy of the open chain. The chain maps to free fermions, so
##  that energy is minus the sum of the singular values of the n x n bidiagonal matrix with B on the diagonal and J
##  on the superdiagonal.
#######################################################################################################################

exact_energy <- function(n, J, B) {                                        ## Exact ground-state energy of the open chain
  M <- diag(B, n)
  M[cbind(1:(n-1), 2:n)] <- J
  -sum(svd(M, nu=0, nv=0)$d)
}

exact_correlations <- function(n, J, B, ref) {          ## Exact <sz_ref sz_j> of the open chain for every site j
  ## With Majorana operators (a_1, b_1, ..., a_n, b_n), H = (i/4) g^T A g and the ground state has
  ## <g_p g_q> = delta_pq + sign(iA)_pq. The correlation <sz_i sz_k> (i < k) is the determinant of <-i b_p a_(q+1)>
  ## for p, q = i, ..., k-1. This agrees with exact diagonalization of 8 spins to 1e-15.
  ai <- 2*(1:n) - 1; bi <- 2*(1:n)
  A <- matrix(0, 2*n, 2*n)
  A[cbind(ai, bi)] <- 2*B; A[cbind(bi, ai)] <- -2*B
  A[cbind(bi[-n], ai[-1])] <- 2*J; A[cbind(ai[-1], bi[-n])] <- -2*J
  ev <- eigen(1i*A, symmetric=TRUE)
  C <- Re(-1i*(ev$vectors %*% diag(sign(ev$values)) %*% Conj(t(ev$vectors))))
  sapply(1:n, function(j) {
    if (j == ref) return(1)
    p <- min(ref, j):(max(ref, j) - 1)
    det(matrix(C[cbind(rep(bi[p], times=length(p)), rep(ai[p+1], each=length(p)))], length(p)))
  })
}

product_state <- function(n, J, B) {   ## Best product state (mean field): every spin tilted on its own, <sz_j> = z_j
  ## Each spin points along its own field, J (z_(j-1) + z_(j+1)) along z and B along x, repeated until it settles.
  ## It stays ordered up to B = 2J, twice the critical field, and has no correlations beyond z_i z_j.
  z <- rep(1, n)
  repeat {
    h <- J*(c(0, z[-n]) + c(z[-1], 0))
    new <- h/sqrt(h^2 + B^2)
    if (max(abs(new - z)) < 1e-12) break
    z <- new
  }
  list(z=z, energy=-J*sum(z[-1]*z[-n]) - B*sum(sqrt(1 - z^2)))
}

read_npz <- function(file, name) {
  ## One array of a NumPy .npz archive, as the program writes it: little-endian real or complex numbers in Fortran's
  ## order, which is also R's. The archive isn't compressed, but unz would read it either way.
  con <- unz(file, paste0(name, '.npy'), 'rb'); on.exit(close(con))
  version <- as.integer(readBin(con, 'raw', 8)[7])
  len <- readBin(con, 'integer', 1, size=if (version == 1) 2 else 4, signed=version != 1, endian='little')
  header <- rawToChar(readBin(con, 'raw', len))
  type <- sub(".*'descr': *'([^']+)'.*", '\\1', header)                              ## '<f4' is real32, '<c8' complex
  dims <- as.integer(strsplit(gsub(' ', '', sub('.*\\(([^)]*)\\).*', '\\1', header)), ',')[[1]])
  stopifnot(grepl('^<[fc]', type), length(dims) == 1 || grepl("'fortran_order': True", header))
  parts <- if (substr(type, 2, 2) == 'c') 2 else 1
  x <- readBin(con, 'numeric', parts*prod(dims), size=as.integer(substring(type, 3))/parts, endian='little')
  if (parts == 2) x <- complex(real=x[c(TRUE, FALSE)], imaginary=x[c(FALSE, TRUE)])
  if (length(dims) > 1) dim(x) <- dims
  x
}

themes <- list(                                                                       ## Colours of GitHub's two themes
  light = list(bg='#ffffff', fg='#1f2328', muted='#59636e', grid='#e6eaef', axis='#d1d9e0', accent='#0969da',
               grey='#818b98', band='#0969da33'),
  dark  = list(bg='#0d1117', fg='#f0f6fc', muted='#9198a1', grid='#21262d', axis='#3d444d', accent='#4493f8',
               grey='#656c76', band='#4493f833')
)
font <- 'Adwaita Sans'

percent <- function(x) {                                                    ## 1e-4 -> "0.01%", 0.1 -> "10%", and so on
  sapply(x, function(v) paste0(format(100*v, scientific=FALSE, drop0trailing=TRUE, trim=TRUE), '%'))
}

open_figure <- function(name, th, width, height) {
  svg(sprintf('./data/%s_%s.svg', name, names(themes)[sapply(themes, identical, th)]), width=width, height=height,
      family=font, bg=th$bg)
  par(fg=th$fg, col.axis=th$muted, col.lab=th$fg, col.main=th$fg, bg=th$bg, las=1, mgp=c(2.6, 0.6, 0), tcl=-0.25,
      cex.axis=0.85, cex.lab=0.95)
}

log_axis <- function(side, lo, hi, th) {                                       ## Decades, labelled in percent, with grid
  at <- 10^(ceiling(log10(lo)):floor(log10(hi)))
  axis(side, at=at, labels=percent(at), col=NA, col.ticks=th$axis)
  if (side == 2) abline(h=at, col=th$grid, lwd=0.8) else abline(v=at, col=th$grid, lwd=0.8)
}

title_block <- function(title, subtitle, th) {
  mtext(title, side=3, line=2.1, adj=0, cex=1.15, font=2, col=th$fg)
  mtext(subtitle, side=3, line=0.9, adj=0, cex=0.85, col=th$muted)
}

## Correlations against distance, from the field sweep ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
## Fields from 0.4 to 0.6 are left out: near the critical point at B = J the network stays too ordered (issue #18).
n <- 64; J <- 0.5
corr <- read.csv('./data/field_sweep/correlations.csv')
middle <- n %/% 2 + 1
distance <- 1:(n - middle)
by_distance <- function(v) sapply(distance, function(d) mean(v[c(middle - d, middle + d)]))    ## Mean of the two sides
shown <- lapply(c(0.3, 0.7, 0.9), function(B) {
  z <- product_state(n, J, B)$z
  list(B=B, phase=if (B < J) 'ordered' else 'disordered',
       network=by_distance(corr$correlation[abs(corr$B - B) < 1e-9]),
       exact=by_distance(exact_correlations(n, J, B, middle)), product=by_distance(z[middle]*z))
})

for (th in themes) {
  open_figure('correlations', th, width=8, height=3.9)
  layout(matrix(1:3, nrow=1), widths=c(1.16, 1, 1))
  par(oma=c(0, 0, 3.6, 0), cex=0.83)
  for (k in seq_along(shown)) {
    s <- shown[[k]]
    par(mar=c(4, if (k == 1) 4.2 else 1.6, 2.2, 0.8))
    plot(NA, xlim=c(0, 32), ylim=c(-0.03, 1), axes=FALSE, xlab='Distance in sites',
         ylab=if (k == 1) 'Correlation' else '')
    abline(h=seq(0, 1, 0.25), col=th$grid, lwd=0.8)
    axis(1, at=seq(0, 32, 8), col=NA, col.ticks=th$axis)
    if (k == 1) axis(2, at=seq(0, 1, 0.25), col=NA, col.ticks=th$axis)
    lines(distance, s$product, col=th$grey, lwd=1.6, lty=3)
    lines(distance, s$exact, col=th$grey, lwd=1.6)
    points(distance, s$network, pch=21, cex=1, lwd=0.8, col=th$bg, bg=th$accent)
    mtext(sprintf('B = %.1f, %s', s$B, s$phase), side=3, line=0.5, adj=0, font=2, cex=0.78)
    if (k == 2) legend('topright', legend=c('Network', 'Exact', 'Product state'), pch=c(19, NA, NA), lty=c(NA, 1, 3),
                       lwd=c(NA, 1.6, 1.6), col=c(th$accent, th$grey, th$grey), bty='n', cex=0.9, text.col=th$fg)
  }
  mtext('The network learns how correlations fall off with distance', side=3, line=2, adj=0.012, outer=TRUE, cex=1.15,
        font=2, col=th$fg)
  mtext('Correlation with the middle spin of a 64-spin chain, J = 0.5, averaged over the last 100 epochs', side=3,
        line=0.8, adj=0.012, outer=TRUE, cex=0.85, col=th$muted)
  dev.off()
}

## Training curves of the two long chains ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
chains <- list(
  list(file='./data/energies_A.csv', correlations='./data/correlations_A.csv.gz', n=1024,
       J=-0.5, B=0.1, label='Antiferromagnet, 1024 spins'),
  list(file='./data/energies_F.csv', correlations='./data/correlations_F.csv.gz', n=1000,
       J=0.5,  B=0.1, label='Ferromagnet, 1000 spins')
)
for (k in seq_along(chains)) {
  ch <- chains[[k]]
  d <- read.csv(ch$file, header=TRUE)
  ch$e0 <- exact_energy(ch$n, abs(ch$J), abs(ch$B))
  ch$rel <- (d$Energy - ch$e0)/abs(ch$e0)
  ch$variance <- d$Variance/ch$n                                         ## Variance of the local energy, per spin
  corrs <- as.matrix(read.csv(gzfile(ch$correlations)))                              ## Sites in rows, epochs in columns
  aligned <- if (ch$J < 0) (-1)^(seq_len(ch$n) - (ch$n %/% 2 + 1)) else 1        ## Signs of the perfectly ordered chain
  ch$order <- colMeans(corrs*aligned)
  chains[[k]] <- ch
}

running_mean <- function(x, k) {                                  ## Centred mean over k values, fewer at the ends
  h <- k %/% 2
  sapply(seq_along(x), function(i) mean(x[max(1, i-h):min(length(x), i+h)]))
}

spread_labels <- function(y, gap) {                       ## Moves label positions apart until they are gap apart
  o <- order(y); z <- y[o]
  for (i in seq_along(z)[-1]) z[i] <- max(z[i], z[i-1] + gap)
  z <- z - (mean(z) - mean(y[o]))                                          ## Keep the group centred where it was
  y[o] <- z; y
}

epoch_axis <- function(th) {                                                         ## Epochs on a log axis, with grid
  at <- c(1, 3, 10, 30, 100, 300, 1000)
  abline(v=at, col=th$grid, lwd=0.8)
  axis(1, at=at, col=NA, col.ticks=th$axis)
}

smooth <- function(x) { m <- running_mean(x, 21); m[1:30] <- x[1:30]; m }     ## Keeps the sharp early change unsmoothed

draw_chains <- function(field, th, lo=-Inf) {            ## Each epoch faintly, and the 21-epoch running mean over it
  for (k in rev(seq_along(chains))) {                                     ## The headline chain is drawn last, on top
    col <- if (k == 1) th$accent else th$grey
    y <- chains[[k]][[field]]; m <- smooth(y)
    lines(seq_along(y), ifelse(y > lo, y, NA), col=adjustcolor(col, alpha.f=0.3), lwd=0.8)      ## None at or below lo
    lines(seq_along(m), ifelse(m > lo, m, NA), col=col, lwd=if (k == 1) 2 else 1.6)
  }
}

label_chains <- function(y, text, th) {                       ## Names each chain at the right, beside a key of its line
  x <- 10^(par('usr')[2] + c(0.015, 0.05, 0.065)*diff(par('usr')[1:2]))
  for (k in seq_along(chains)) {
    segments(x[1], y[k], x[2], y[k], col=if (k == 1) th$accent else th$grey, lwd=2, xpd=NA)
    text(x[3], y[k], labels=text[k], adj=0, xpd=NA, cex=0.8, col=th$fg, font=if (k == 1) 2 else 1)
  }
}

names_of <- sapply(chains, function(ch) ch$label)
last <- function(field) sapply(chains, function(ch) mean(tail(ch[[field]], 100)))         ## Mean of the last 100 epochs

for (th in themes) {
  open_figure('training', th, width=8, height=6.6)
  layout(matrix(1:2, ncol=1), heights=c(1.45, 1))
  par(cex=1)

  ## Energy
  par(mar=c(2.2, 5.8, 4.4, 11.5))
  lo <- 1e-6; hi <- 1
  plot(NA, xlim=c(1, 1000), ylim=c(lo, hi), log='xy', axes=FALSE, xlab='', ylab='')
  mtext('Energy above exact', side=2, line=4.4, cex=0.95, las=0)
  log_axis(2, lo, hi, th); epoch_axis(th)
  draw_chains('rel', th, lo)
  label_chains(10^spread_labels(log10(pmax(last('rel'), lo)), 0.9),
               sprintf('%s\n%s above exact', names_of, percent(signif(last('rel'), 2))), th)
  title_block('A neural network learns the ground state of a quantum spin chain',
              'At B = 0.1. The spins line up within a few epochs, and then the training refines the energy', th)

  ## Order
  par(mar=c(4, 5.8, 1.2, 11.5))
  plot(NA, xlim=c(1, 1000), ylim=c(0, 1), log='x', axes=FALSE, xlab='Training epoch', ylab='')
  mtext('Average order', side=2, line=4.4, cex=0.95, las=0)
  abline(h=seq(0, 1, 0.25), col=th$grid, lwd=0.8)
  axis(2, at=seq(0, 1, 0.25), col=NA, col.ticks=th$axis); epoch_axis(th)
  draw_chains('order', th)
  dev.off()
}

## Every configuration of a chain of 12 spins ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
## The network trained on 12 spins with J = 0.5 and B = 0.8 is small enough to evaluate on all 2^12 configurations.
n <- 12; J <- 0.5; B <- 0.8
configurations <- as.matrix(expand.grid(rep(list(0:1), n)))               ## One per row; spin j is bit j-1 of its index
index <- 0:(2^n - 1)
coupling <- -J*rowSums((1 - 2*configurations[, -1])*(1 - 2*configurations[, -n]))
hamiltonian <- function(psi) {                                                               ## H applied to a state psi
  coupling*psi - B*rowSums(sapply(1:n, function(j) psi[bitwXor(index, 2^(j-1)) + 1]))
}

softplus <- function(z) ifelse(Re(z) > 0, z + log(1 + exp(-z)), log(1 + exp(z)))                    ## As in the program
a <- read_npz('./data/small_chain.npz', 'a')
b <- read_npz('./data/small_chain.npz', 'b')
w <- read_npz('./data/small_chain.npz', 'w')
theta <- sweep(configurations %*% t(w), 2, Conj(b), '+')
log_psi <- drop(configurations %*% a) + rowSums(softplus(theta))
network <- exp(log_psi - max(Re(log_psi)))
network <- network/sqrt(sum(Mod(network)^2))

ground <- rep(2^(-n/2), 2^n)                          ## Power iteration on n - H, whose largest eigenvalue is n - E_0
for (k in 1:1500) { ground <- n*ground - hamiltonian(ground); ground <- ground/sqrt(sum(ground^2)) }
stopifnot(abs(sum(ground*hamiltonian(ground)) - exact_energy(n, J, B)) < 1e-9)
overlap <- Mod(sum(ground*network))^2

for (th in themes) {
  open_figure('small_chain', th, width=6, height=5.6)
  par(mar=c(4.2, 5.4, 4.4, 1.2))
  lim <- 10^c(floor(log10(min(ground^2, Mod(network)^2))), -2)
  plot(NA, xlim=lim, ylim=lim, log='xy', axes=FALSE, xlab='Exact probability', ylab='')
  mtext('Probability from the network', side=2, line=4, cex=0.95, las=0)
  log_axis(1, lim[1], lim[2], th); log_axis(2, lim[1], lim[2], th)
  lines(lim, lim, col=th$grey, lwd=1.6)
  points(ground^2, Mod(network)^2, pch=16, cex=0.5, col=adjustcolor(th$accent, alpha.f=0.35))
  text(lim[2]/1.5, lim[2]/1.1, 'equal', adj=c(1, 0), cex=0.8, col=th$muted)
  title_block('The network matches the whole wavefunction',
              sprintf('All 4,096 configurations of 12 spins, J = 0.5, B = 0.8; overlap %.1f%%', 100*overlap), th)
  dev.off()
}

## Variance of the energy of the two long chains ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
for (th in themes) {
  open_figure('variance', th, width=8, height=4.4)
  par(mar=c(4, 5.8, 4.4, 11.5))
  lo <- 1e-6; hi <- 1
  plot(NA, xlim=c(1, 1000), ylim=c(lo, hi), log='xy', axes=FALSE, xlab='Training epoch', ylab='')
  mtext('Energy variance per spin', side=2, line=4.4, cex=0.95, las=0)
  at <- 10^(-6:0)
  abline(h=at, col=th$grid, lwd=0.8)
  axis(2, at=at, labels=format(at, scientific=FALSE, drop0trailing=TRUE, trim=TRUE), col=NA, col.ticks=th$axis)
  epoch_axis(th)
  draw_chains('variance', th, lo)
  label_chains(10^spread_labels(log10(last('variance')), 0.7), names_of, th)
  title_block('The variance shows convergence without the exact answer',
              'It is zero for an exact eigenstate. The same two chains at B = 0.1', th)
  dev.off()
}

## Sweep of the transverse field across the critical point ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
n <- 64; J <- 0.5
corr <- read.csv('./data/field_sweep/correlations.csv')
fields <- sort(unique(corr$B))
middle <- n %/% 2 + 1
far <- abs(seq_len(n) - middle) >= n %/% 4                                ## Sites at least a quarter of the chain away
sweep <- data.frame(B=fields)
sweep$order <- sapply(fields, function(B) mean(corr$correlation[corr$B == B][far]))
sweep$e0 <- sapply(fields, function(B) exact_energy(n, J, B))
final <- t(sapply(fields, function(B) tail(read.csv(sprintf('./data/field_sweep/energies_B%.2f.csv', B)), 1)))
sweep$energy <- unlist(final[, 1]); sweep$error <- unlist(final[, 2])
sweep$rel <- (sweep$energy - sweep$e0)/abs(sweep$e0)

grid <- seq(0.01, 0.99, by=0.01)                                         ## Exact long-range order of the same chain
exact_order <- sapply(grid, function(B) mean(exact_correlations(n, J, B, middle)[far]))
product <- lapply(grid, function(B) product_state(n, J, B))
product_order <- sapply(product, function(p) mean(p$z[middle]*p$z[far]))
product_rel <- mapply(function(p, B) { e0 <- exact_energy(n, J, B); (p$energy - e0)/abs(e0) }, product, grid)

for (th in themes) {
  open_figure('field_sweep', th, width=8, height=4.6)
  layout(matrix(1:2, nrow=1))
  par(oma=c(0, 0, 3.4, 0))

  ## Long-range order
  par(mar=c(4, 4.2, 2.2, 1))
  plot(NA, xlim=c(0, 1), ylim=c(0, 1.05), axes=FALSE, xlab='Transverse field B', ylab='Correlation across the chain')
  abline(h=seq(0, 1, 0.25), col=th$grid, lwd=0.8)
  axis(1, col=NA, col.ticks=th$axis); axis(2, at=seq(0, 1, 0.25), col=NA, col.ticks=th$axis)
  abline(v=J, col=th$axis, lty=2)
  text(J, 1.03, 'critical point B = J', pos=4, cex=0.75, col=th$muted)
  lines(grid, product_order, col=th$grey, lwd=1.4, lty=3)
  lines(grid, exact_order, col=th$grey, lwd=1.4)
  points(sweep$B, sweep$order, pch=19, cex=0.9, col=th$accent)
  legend(0.55, 1, legend=c('Network', 'Exact', 'Product state'), col=c(th$accent, th$grey, th$grey),
         pch=c(19, NA, NA), lty=c(NA, 1, 3), lwd=c(NA, 1.4, 1.4), bty='n', cex=0.78, text.col=th$fg)
  mtext('Order', side=3, line=0.6, adj=0, font=2, cex=0.9)

  ## Accuracy
  lo <- 1e-6; hi <- 1e-1
  par(mar=c(4, 5.8, 2.2, 1))
  plot(NA, xlim=c(0, 1), ylim=c(lo, hi), log='y', axes=FALSE, xlab='Transverse field B', ylab='')
  mtext('Energy above the exact ground state', side=2, line=4.4, cex=0.95, las=0)
  log_axis(2, lo, hi, th)
  axis(1, col=NA, col.ticks=th$axis)
  abline(v=J, col=th$axis, lty=2)
  lines(grid[product_rel > lo], product_rel[product_rel > lo], col=th$grey, lwd=1.4, lty=3)
  ok <- sweep$rel > lo
  segments(sweep$B[ok], pmax(sweep$rel[ok] - sweep$error[ok]/abs(sweep$e0[ok]), lo), sweep$B[ok],
           sweep$rel[ok] + sweep$error[ok]/abs(sweep$e0[ok]), col=th$accent)
  points(sweep$B[ok], sweep$rel[ok], pch=19, cex=0.9, col=th$accent)
  mtext('Accuracy', side=3, line=0.6, adj=0, font=2, cex=0.9)

  mtext('The network learns both phases, least accurately near the critical point', side=3, line=1.9, adj=0.02,
        outer=TRUE, cex=1.15, font=2, col=th$fg)
  mtext('Ferromagnetic chain of 64 spins, J = 0.5, 64 hidden units; energies against the exact energy of each chain', side=3, line=0.7, adj=0.02,
        outer=TRUE, cex=0.85, col=th$muted)
  dev.off()
}
