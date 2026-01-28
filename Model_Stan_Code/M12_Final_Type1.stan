
// Title: Midge Stan code - Negative Binomial - New Priors
// Author: Stacy Mowry + Carly Barbera 


data{
  int o[156];
  int RE[156];
  int s[156];
  int hb_1[156];
  int hb_2[156];
  int hb_3[156];
  vector[156] h;
  vector[156] hraw;
  vector[156] d;
  vector[156] time;
}
parameters{
  vector[32] b_0_l;
  real <lower=0> b_1_e;
  real <lower=0> b_2_e;
  real  b_3_e;
  real <lower=0> sigma_b_0_l;
  real <lower=0> t_m1;
  real <lower=0, upper=1> t_m2;
  real b_1_m;
  real b_2_m;
  real b_3_m;
  real  b_4_m;
  real b_5_m;
  real b_6_m;
  real b_7_m;
  real b_0_m;
  real <lower=0, upper=1> m_m;
  real<lower=0> phi;
}
model{
  vector[156] m;
  vector[156] e;
  vector[156] lambda;
  b_1_m ~ normal( 0 , 2 );
  b_2_m ~ normal( 0 , 2 );
  b_3_m ~ normal( 0 , 2 );
  b_4_m ~ normal( 0 , 2 );
  b_5_m ~ normal( 0 , 2 );
  b_6_m ~ normal( 0 , 2 );
  b_7_m ~ normal( 0 , 2 );
  b_0_m ~ normal( 0 , 2 );
  t_m1 ~ gamma( 3 , 1 );
  t_m2 ~ uniform( 0 , 1 );
  b_0_l ~ normal( 0 , sigma_b_0_l );
  sigma_b_0_l ~ exponential(1);
  m_m ~ uniform( 0 , 1 );
  phi ~ gamma( 3 , 1 );
  for ( i in 1:156 ) {
    lambda[i] = hraw[i]*(exp(b_0_m*(1-t_m1*(time[i]-(t_m2))^2) +
                               b_1_m*s[i] + 
                               b_2_m*(1-d[i]+m_m) +
                               b_3_m*h[i] +
                               b_4_m*(1-d[i]+m_m)*h[i] +
                               b_5_m*hb_1[i] +   
                               b_6_m*hb_2[i] +
                               b_7_m*hb_3[i] +
                               b_0_l[RE[i]]));
  }
  b_1_e ~ gamma( 3 , 1 );
  b_2_e ~ gamma( 3 , 1 );
  b_3_e ~ normal( 0 , 2 );
  for ( i in 1:156 ) {
    e[i] = b_1_e * d[i] - b_2_e * h[i] +
      b_3_e * d[i] * h[i];
    e[i] = inv_logit(e[i]);
  }
  for ( i in 1:156 ) {
    m[i] = e[i] * (lambda[i]/hraw[i]);
  }
  o ~ neg_binomial_2( m, phi );
}
generated quantities{
  vector[156] log_lik;
  vector[156] e;
  vector[156] lambda;
  vector[156] m;
  for (i in 1:156){
    e[i] = b_1_e * d[i] - b_2_e * h[i] +
      b_3_e * d[i] * h[i];
    e[i] = inv_logit(e[i]);
  }
  for (i in 1:156){
    lambda[i] = hraw[i]*(exp(b_0_m*(1-t_m1*(time[i]-(t_m2))^2) +
                               b_1_m*s[i] + 
                               b_2_m*(1-d[i]+m_m) +
                               b_3_m*h[i] +   
                               b_4_m*(1-d[i]+m_m)*h[i] +
                               b_5_m*hb_1[i] +  
                               b_6_m*hb_2[i] +
                               b_7_m*hb_3[i] +
                               b_0_l[RE[i]]));
  }
  for (i in 1:156){
    m[i] = e[i] * (lambda[i]/hraw[i]);
  }
  for (i in 1:156){
    log_lik[i] = neg_binomial_2_lpmf( o[i] | m[i], phi );
  }
}
