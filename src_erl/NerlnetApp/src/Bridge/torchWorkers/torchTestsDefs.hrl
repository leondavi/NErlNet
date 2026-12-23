%%%-------------------------------------------------------------------
%%% @author David Leon
%%%
%%% torchTests definitions (libtorch NIF unit tests).
%%%-------------------------------------------------------------------

-include("torchDefs.hrl").

-define(NERLTEST_PRINT_STR, "[NERLTEST-TORCH] ").

-define(TORCH_TEST_FEATURES, 4).
-define(TORCH_TEST_CLASSES, 2).
-define(TORCH_TEST_BATCH, 32).
-define(TORCH_TEST_TRAIN_ROUNDS, 40).
-define(TORCH_TEST_CONCURRENT_PROCS, 8).
-define(TORCH_TEST_ENCODE_ROUNDS, 20).
-define(TORCH_TEST_REPLY_TIMEOUT_MS, 30000).
-define(TORCH_TEST_CHECKPOINT_PREFIX, "nerlnet-torch-tests-checkpoint-"). % + unique, in $TMPDIR

-include("torchTestsModels.hrl").
