problems <- function(d) check_scene(diagram_scene(d), d$nodes, d$edges)

# "from -> to:slot:symbol", sorted: the whole structure of a diagram as text
arrows <- function(d) sort(vapply(d$edges, function(e) sprintf("%s -> %s:%s:%s", e$from, e$to, e$slot, e$key), ""))

dists <- function(d) vapply(Filter(function(n) n$type == "dist", d$nodes), `[[`, "", "dist")

regression <- function() bayes_diagram(
  y[i] ~ student_t(nu, mu[i], sigma),
  mu[i] <- beta[0] + beta[1] * x[i],
  beta[0] ~ normal(M[0], S[0]),
  beta[1] ~ normal(M[1], S[1]),
  sigma ~ uniform(L, H),
  nu ~ exponential(K))

two_level <- function() bayes_diagram(
  y[i | s] ~ bernoulli(theta[s]),
  theta[s] ~ beta(mode = omega, concentration = kappa),
  omega ~ beta(A[omega], B[omega]),
  kappa - 2 ~ gamma(S[kappa], R[kappa]))

varying <- function() bayes_diagram(
  y[i] ~ normal(mu[i], sigma), mu[i] <- a[s[i]] + b[s[i]] * x[i],
  a[s] ~ normal(mu[a], sigma[a]), b[s] ~ normal(mu[b], sigma[b]),
  mu[a] ~ normal(0, 10), sigma[a] ~ half_cauchy(5), mu[b] ~ normal(0, 10), sigma[b] ~ half_cauchy(5),
  sigma ~ half_t(3, 10), index = c("i", "s"))

jags <- function(code, ...) as_bayes_diagram(jags_model(code), quiet = TRUE, ...)
