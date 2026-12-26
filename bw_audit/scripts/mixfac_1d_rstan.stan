// Exact 1D Mixed Binary / Ordinal / Metric Probit Factor Model
// Matching Devin Caughey's dbmm (mixfac_probit.stan) with D=1, constant_alpha=1, separate_eta=TRUE
functions {
  vector p2l_vector(vector x) {
    return x .* (1.5976 + 0.07056 * x .* x);
  }
}
data {
  int<lower=1> J;
  int<lower=1> T;
  // Binary items
  int<lower=0> N_binary;
  int<lower=0> I_binary;
  array[N_binary] int<lower=0,upper=1> yy_binary;
  array[N_binary] int<lower=1> ii_binary;
  array[N_binary] int<lower=1> jj_binary;
  array[N_binary] int<lower=1> tt_binary;
  // 3-category ordinal (trichotomous) items
  int<lower=0> N_trichot;
  int<lower=0> I_trichot;
  array[N_trichot] int<lower=1,upper=3> yy_trichot;
  array[N_trichot] int<lower=1> ii_trichot;
  array[N_trichot] int<lower=1> jj_trichot;
  array[N_trichot] int<lower=1> tt_trichot;
  // 4-category ordinal items
  int<lower=0> N_ord4;
  int<lower=0> I_ord4;
  array[N_ord4] int<lower=1,upper=4> yy_ord4;
  array[N_ord4] int<lower=1> ii_ord4;
  array[N_ord4] int<lower=1> jj_ord4;
  array[N_ord4] int<lower=1> tt_ord4;
  // Metric items
  int<lower=0> N_metric;
  int<lower=0> I_metric;
  vector[N_metric] yy_metric;
  array[N_metric] int<lower=1> ii_metric;
  array[N_metric] int<lower=1> jj_metric;
  array[N_metric] int<lower=1> tt_metric;
}
parameters {
  matrix[T, J] eta_raw;
  vector[I_binary] alpha_binary;
  vector[I_binary] lambda_binary;
  array[I_trichot] ordered[2] kappa_trichot;
  vector[I_trichot] lambda_trichot;
  array[I_ord4] ordered[3] kappa_ord4;
  vector[I_ord4] lambda_ord4;
  vector[I_metric] alpha_metric;
  vector[I_metric] lambda_metric;
  vector<lower=0>[I_metric] sigma_metric;
}
model {
  // Priors (matching dbmm)
  to_vector(eta_raw) ~ std_normal();
  alpha_binary ~ std_normal();
  lambda_binary ~ std_normal();
  for (i in 1:I_trichot) kappa_trichot[i] ~ std_normal();
  lambda_trichot ~ std_normal();
  for (i in 1:I_ord4) kappa_ord4[i] ~ std_normal();
  lambda_ord4 ~ std_normal();
  alpha_metric ~ std_normal();
  lambda_metric ~ std_normal();
  sigma_metric ~ student_t(3, 0, 1);

  // Binary likelihood
  if (N_binary > 0) {
    vector[N_binary] nu_b;
    for (n in 1:N_binary) {
      nu_b[n] = alpha_binary[ii_binary[n]] + lambda_binary[ii_binary[n]] * eta_raw[tt_binary[n], jj_binary[n]];
    }
    yy_binary ~ bernoulli_logit(p2l_vector(nu_b));
  }
  // Trichotomous likelihood
  if (N_trichot > 0) {
    vector[N_trichot] nu_t;
    for (n in 1:N_trichot) {
      nu_t[n] = lambda_trichot[ii_trichot[n]] * eta_raw[tt_trichot[n], jj_trichot[n]];
    }
    vector[N_trichot] lp_t = p2l_vector(nu_t);
    for (n in 1:N_trichot) {
      yy_trichot[n] ~ ordered_logistic(lp_t[n], kappa_trichot[ii_trichot[n]]);
    }
  }
  // 4-category ordinal likelihood
  if (N_ord4 > 0) {
    vector[N_ord4] nu_o;
    for (n in 1:N_ord4) {
      nu_o[n] = lambda_ord4[ii_ord4[n]] * eta_raw[tt_ord4[n], jj_ord4[n]];
    }
    vector[N_ord4] lp_o = p2l_vector(nu_o);
    for (n in 1:N_ord4) {
      yy_ord4[n] ~ ordered_logistic(lp_o[n], kappa_ord4[ii_ord4[n]]);
    }
  }
  // Metric likelihood
  if (N_metric > 0) {
    vector[N_metric] nu_m;
    vector[N_metric] sig_m;
    for (n in 1:N_metric) {
      nu_m[n] = alpha_metric[ii_metric[n]] + lambda_metric[ii_metric[n]] * eta_raw[tt_metric[n], jj_metric[n]];
      sig_m[n] = sigma_metric[ii_metric[n]];
    }
    yy_metric ~ normal(nu_m, sig_m);
  }
}
