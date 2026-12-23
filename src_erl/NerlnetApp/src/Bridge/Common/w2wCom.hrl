-include_lib("kernel/include/logger.hrl").
-include("workerDefinitions.hrl").

-define(W2WCOM_INBOX_Q_ATOM, worker_to_worker_inbox_queue).
-define(W2WCOM_ATOM, worker_to_worker_msg).
-define(W2WCOM_TOKEN_CAST_ATOM, worker_to_worker_token_cast).
%% inbound multicast (already routed by the sender's client - deliver locally only)
-define(W2WCOM_MULTICAST_IN_ATOM, w2w_multicast_in).
-define(SYNC_INBOX_TIMEOUT, 30000). % 30 seconds
-define(SYNC_INBOX_TIMEOUT_NO_LIMIT, 36000000). % 36000 seconds = 10 hours , no limit
-define(DEFAULT_SYNC_INBOX_BUSY_WAITING_SLEEP, 5). % 5 milliseconds
%% legacy inbox of plain data messages: bounded (nothing in the tree drains it),
%% the oldest message is dropped and counted (worker stats key below)
-define(W2WCOM_INBOX_MAX_MESSAGES, 1000).
-define(W2W_STATS_INBOX_DROPPED, w2w_inbox_dropped).
%% events delivered directly to the worker (or its registered handler), never stored in the inbox
-define(W2W_EVENT_FL, fl).
-define(SUPPORTED_EVENTS , [post_train_update, start_stream, end_stream, ?W2W_EVENT_FL]).
%% worker statistics keys (collaborative learning traffic)
-define(W2W_STATS_FL_BYTES_SENT, fl_bytes_sent).
-define(W2W_STATS_FL_BYTES_RECEIVED, fl_bytes_received).
-define(W2W_STATS_FL_MESSAGES_SENT, fl_messages_sent).
-define(W2W_STATS_FL_MESSAGES_RECEIVED, fl_messages_received).
