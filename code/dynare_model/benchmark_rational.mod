// =========================================================
// Benchmark: Rational Representative Agent NK Model
//
// Standard 3-equation NK model: Phillips curve, IS/Euler,
// Taylor rule. Single household with full attention (gamma=1):
// uses model-consistent rational expectation pi(+1) directly.
//
// "Inflation shock" = 1 s.d. cost-push innovation (eps_cp).
// IRFs: inflation, consumption/output, welfare.
// =========================================================

// addpath('/Applications/Dynare/6.4-arm64/matlab')

var
    pi          // inflation (endogenous, NK Phillips curve)
    i           // nominal interest rate (Taylor rule)
    y           // aggregate output = consumption
    c           // representative-household consumption
    e_cp        // cost-push shock (AR(1) state)
    welfare     // instantaneous welfare (= c under log utility)
;

varexo eps_cp;  // structural cost-push innovation

parameters
    beta        // quarterly discount factor
    kappa       // slope of Phillips curve
    rho_e       // persistence of cost-push shock
    sigma       // inverse EIS (= 1 for log utility)
    phi_pi      // Taylor rule: inflation response
    phi_x       // Taylor rule: output gap response
;

// ---- Calibration (quarterly) ----------------------------
beta   = 0.99;  // standard quarterly discount factor
kappa  = 0.13;  // standard NK slope (Gali 2015)
rho_e  = 0.50;  // cost-push persistence
sigma  = 1.00;  // log utility
phi_pi = 1.50;  // satisfies Taylor principle
phi_x  = 0.50;

model(linear);

// (1) NK Phillips curve (firms use rational expectations)
pi = beta*pi(+1) + kappa*y + e_cp;

// (2) Cost-push shock process
e_cp = rho_e*e_cp(-1) + eps_cp;

// (3) Euler equation (rational: perceived real rate = i - pi(+1))
c = c(+1) - (1/sigma)*(i - pi(+1));

// (4) Market clearing
y = c;

// (5) Taylor rule
i = phi_pi*pi + phi_x*y;

// (6) Welfare (log utility: W_t = log C_t ≈ c_t in deviations)
welfare = c;

end;

initval;
    pi = 0; i = 0; y = 0; c = 0; e_cp = 0; welfare = 0;
end;

shocks;
    var eps_cp = 1;  // unit-variance cost-push innovation
end;

stoch_simul(order=1, irf=20) pi c y welfare i e_cp;
