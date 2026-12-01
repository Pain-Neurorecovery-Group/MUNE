pacman::p_load(poisbinom)

log_sum_exp = function(a, b) {
  log(exp(a)+exp(b))
}

##Data
theta = runif(5)

y = rpoisbinom(1, theta)

## Poibin
U = length(theta) #int N = rows(theta);
alpha = matrix(nrow = U+1, ncol = U+1) #matrix[N + 1, N + 1] alpha;  

if (y < 0|y > U){
  stop("y out of range: must be between 0 and N") # if (y < 0 || y > N) reject("poisson binomial variate y out of range, y = ", y,  " N = ", N);
}
      
for (u in 1:U){
  if(theta[u]<0|theta[u]>1){
    stop("poisson binomial parameter out of range") # Other check 
  }
}

if (U==0){
  lp = ifelse(y==0, 0, -Inf) # log prob of observing 0 when 0 attempts = 1 (log(1) = 0)/ log prob of observing 1 when 0 attempts = 0 (log(0) = -Inf)
}      

if(y == 0){
  lp = sum(log(1-theta)) # log prob of observing 0 sucesses is just the sum of  log(1 - theta) 
}

if(y == U){
  lp = sum(log(theta)) # log prob of observing all sucesses is just the sum of  log(theta) 
}

log_theta = log(theta) # vector[N] log_theta = log(theta);
log1m_theta = log(1-theta) # vector[N] log1m_theta = log1m(theta);

alpha[] = -Inf # initiate the matrix with prob 0 (log prob -Inf)

alpha[1,1] = 0 # The prob of observing 0 after 0 attempts is 1 log() = 0

# Loop over all the units      
for (u in 1:U){
  alpha[u+1,1] = alpha[u, 1] + log1m_theta[u] # What is the prob of observing 0 successes after taking into account the next unit
  
  for (suc in seq_len(min(y, u))){
    alpha[u+1, suc+1] = log_sum_exp(alpha[u, suc] + log_theta[u], 
                                    alpha[u, suc + 1] + log1m_theta[u]) #What is the probability of suc successes
    
  alpha[u+1, u+1] = alpha[u,u] + log_theta[u]
    

  }
}
alpha[U + 1, y + 1]

## Weighted Bernoulli

# Calculates the log probability of one specific combination of MU firing and not firing
# k is number of successes, 
# n is total number of elements, 
# elements contains which units fired 
# pp = firing probabilities

lppoibin = function(k, n, elements, pp) {
  
  #initiate logprob
  lp = 0
  
  for (i in seq_len(n)) {
    
    # Initiate indicator
    fire = 0
    
    # check if the j'd item is the i'th unit if so mark it and say it fired
    for (j in seq_len(k)) {if (elements[j] == i) {
        fire = 1}}
    
    # if fire = 1 you add the log probability of it firing
    if (fire == 1) {
      lp = lp + log(pp[i])} else {
      lp = lp + log1p(-pp[i]) # Otherwise you add the failure probability
    }
  }
  
  return(lp)
}

  

U = length(theta)
int C = rows(amplitude_matrix);

    real lp = negative_infinity();

    for (c in 1:C) {

        array[U] int elements;
        int k = 0;
        real mu = sum(amplitude_matrix[c, ]');

for (u in 1:U) {
  if (amplitude_matrix[c, u] > 0) {
    k += 1;
    elements[k] = u;
  }
}

if (mu == y) {
  lp = log_sum_exp(
    lp,
    lppoibin(k, U, elements, pp)
  );
}
  }

return lp;
}