%% Source entity (sourceStatem) definitions

%% Sending frequency is enforced per send by sourceSendingPolicies (elapsed send
%% time is subtracted from each interval), so no overhead factor is applied.
-define(SENDING_FREQUENCY_OVERHEAD_FIX_FACTOR_PERC, 1.0).

-define(PHASE_TRAINING_ATOM, training).
-define(PHASE_PREDICTION_ATOM, prediction).

-define(SOURCE_PUSH_CALL_TIMEOUT_MS, 5000).
