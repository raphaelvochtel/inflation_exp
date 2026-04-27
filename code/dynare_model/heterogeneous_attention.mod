// =========================================================
// Heterogeneous Inflation Attention Model
//
// Standard 3-equation NK model extended with two households
// that differ in their Kalman gain (attention):
//   h1: gamma_h1 = 0.45  (low attention)
//   h2: gamma_h2 = 0.55  (high attention)
//
// Supply side: NK Phillips curve with rational firm expectations.
// Demand side: each household filters actual (endogenous) inflation
// using a steady-state Kalman filter and the AR(1) belief:
//
//   pi_post_h  = (1-gamma_h)*rho_pi*pi_post_h(-1) + gamma_h*pi
//   pi_fcast_h = rho_pi * pi_post_h
//
// rho_pi is the household's *perceived* inflation persistence.
// True inflation persistence is determined by the NK equilibrium.
//
// Households use their subjective forecast in the Euler equation:
//   perceived real rate_h = i - pi_fcast_h
// After a cost-push shock, inattentive households underestimate
// expected inflation => over-perceive real rate => excess saving
// => lower consumption and welfare loss relative to high-attention type.
//
// "Inflation shock" = 1 s.d. cost-push innovation (eps_cp).
// =========================================================

var
    pi           // inflation (endogenous, NK Phillips curve)
    i            // nominal interest rate (Taylor rule)
    y            // aggregate output
    e_cp         // cost-push shock (AR(1) state)

    // Household 1 (low attention: gamma = 0.45)
    pi_tt_h1     // posterior belief: E_t[pi_t]  (pi_{t|t})
    pi_tpt_h1    // inflation forecast: E_t[pi_{t+1}]  (pi_{t+1|t})
    fe_h1        // forecast error: pi_t - pi_{t|t-1}

    // Household 2 (high attention: gamma = 0.55)
    pi_tt_h2
    pi_tpt_h2
    fe_h2
;

varexo eps_cp;  // structural cost-push innovation

parameters
    beta        // quarterly discount factor
    kappa       // slope of Phillips curve
    rho_e       // persistence of cost-push shock
    rho_pi      // households' perceived inflation persistence (AR(1) belief)
    gamma_h1    // Kalman gain: low-attention household
    gamma_h2    // Kalman gain: high-attention household
    sigma       // inverse EIS (= 1 for log utility)
    phi_pi      // Taylor rule: inflation response
    phi_x       // Taylor rule: output gap response
;

// ---- Calibration (quarterly) ----------------------------
beta     = 0.99;  // standard quarterly discount factor
kappa    = 0.13;  // standard NK slope (Gali 2015)
rho_e    = 0.50;  // cost-push persistence
rho_pi   = 0.85;  // households' perceived inflation persistence
gamma_h1 = 0.45;  // low attention  (from paper estimates)
gamma_h2 = 0.55;  // high attention (from paper estimates)
sigma    = 1.00;  // log utility
phi_pi   = 1.50;  // satisfies Taylor principle
phi_x    = 0.50;

model(linear);

// --- (1) NK Phillips curve (firms use rational expectations) ---
pi = beta*pi(+1) + kappa*y + e_cp;

// --- (2) Cost-push shock process -------------------------
e_cp = rho_e*e_cp(-1) + eps_cp;

// --- (3) Household 1 belief updating ---------------------
pi_tt_h1 = (1 - gamma_h1) * pi_tpt_h1(-1) + gamma_h1 * pi;
pi_tpt_h1 = rho_pi * pi_tt_h1;

// --- (4) Household 2 belief updating ---------------------
pi_tt_h2 = (1 - gamma_h2) * pi_tpt_h2(-1) + gamma_h2 * pi;
pi_tpt_h2 = rho_pi * pi_tt_h2;

// --- (5) Aggregate IS (average subjective real rate) -----
// Derived by summing both household Euler equations with equal mass.
// Individual consumption paths are not separately identified in GE
// without bond-market clearing between types; welfare comparison
// runs through forecast errors (eq. 7) instead.
y = y(+1) - (1/sigma)*(i - 0.5*pi_tpt_h1 - 0.5*pi_tpt_h2);

// --- (6) Taylor rule -------------------------------------
i = phi_pi*pi + phi_x*y;

// --- (7) Forecast errors (welfare proxy: larger for low gamma) ---
// fe_h = pi_t - E_{t-1}^h[pi_t] = actual minus last period's forecast
fe_h1 = pi - pi_tpt_h1(-1);
fe_h2 = pi - pi_tpt_h2(-1);

end;

initval;
    pi = 0; i = 0; y = 0; e_cp = 0;
    pi_tt_h1 = 0; pi_tpt_h1 = 0; fe_h1 = 0;
    pi_tt_h2 = 0; pi_tpt_h2 = 0; fe_h2 = 0;
end;

shocks;
    var eps_cp = 1;  // unit-variance cost-push innovation
end;

stoch_simul(order=1, irf=20) pi pi_tpt_h1 pi_tpt_h2 fe_h1 fe_h2 y i e_cp;
