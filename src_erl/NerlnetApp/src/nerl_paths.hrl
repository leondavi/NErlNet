%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc Location of the Nerlnet checkout (home) and of its native build.
%%%
%%% Local functions, included by the NIF loaders (nerlTensorNIF, sourceNIF,
%%% nerlTorchNIF, nerlOnnxNIF) because they resolve the library path inside
%%% -on_load, where calling another module of the application may not work
%%% yet; nerl_paths includes this file as well and exports the functions.
%%%
%%% home/0 precedence:
%%%   1. $NERLNET_HOME
%%%   2. $NERLNET_PATH (older name, same meaning)
%%%   3. the nearest ancestor of this module's beam that holds NerlnetRun.sh
%%%      (a build or release inside the checkout)
%%%   4. NERLNET_HOME of $NERLNET_USER_DIR/install.conf (default
%%%      ~/.nerlnet/install.conf) written by NerlnetInstall.sh; the file is
%%%      parsed as key=value lines, never executed
%%%   5. {error, Message} telling how to fix it
%%% build_dir/0: $NERLNET_BUILD_DIR, else home() ++ ($NERL_BUILD_TYPE | "/build/release").
%%% @end
%%%-------------------------------------------------------------------
-ifndef(NERL_PATHS_HRL).
-define(NERL_PATHS_HRL, true).

-compile({nowarn_unused_function, [home/0, build_dir/0, config_file/1, state_dir/0, user_dir/0,
                                   nerl_paths_env/1, nerl_paths_user_home/0, nerl_paths_ancestor_home/0,
                                   nerl_paths_find_marker/1, nerl_paths_install_conf_home/0,
                                   nerl_paths_conf_value/2, nerl_paths_unquote/1]}).

-define(NERL_PATHS_HOME_MARKER, "NerlnetRun.sh").          % file at the root of a checkout
-define(NERL_PATHS_BUILD_SUFFIX, "/build/release").        % default native build dir below home
-define(NERL_PATHS_INSTALL_CONF, "install.conf").          % in the user dir
-define(NERL_PATHS_HOME_HELP,
        "Nerlnet home not found: set NERLNET_HOME to the Nerlnet checkout "
        "(or NERLNET_BUILD_DIR to its native build directory), or run NerlnetInstall.sh, "
        "which records the checkout in ~/.nerlnet/install.conf").

%% {ok, Home} | {error, Message}
-spec home() -> {ok, string()} | {error, string()}.
home() ->
    case nerl_paths_env("NERLNET_HOME") of
        false ->
            case nerl_paths_env("NERLNET_PATH") of
                false ->
                    case nerl_paths_ancestor_home() of
                        {ok, Home} -> {ok, Home};
                        error -> nerl_paths_install_conf_home()
                    end;
                Path -> {ok, Path}
            end;
        Home -> {ok, Home}
    end.

%% Directory of the native libraries (libnerltensor_nif, libsource_nif, ...).
-spec build_dir() -> {ok, string()} | {error, string()}.
build_dir() ->
    case nerl_paths_env("NERLNET_BUILD_DIR") of
        false ->
            case home() of
                {ok, Home} ->
                    Suffix = case nerl_paths_env("NERL_BUILD_TYPE") of
                                 false -> ?NERL_PATHS_BUILD_SUFFIX;
                                 "/" ++ _ = S -> S;
                                 S -> "/" ++ S
                             end,
                    {ok, Home ++ Suffix};
                Error -> Error
            end;
        Dir -> {ok, Dir}
    end.

%% <home>/config/<Name>
-spec config_file(string()) -> {ok, string()} | {error, string()}.
config_file(Name) ->
    case home() of
        {ok, Home} -> {ok, filename:join([Home, "config", Name])};
        Error -> Error
    end.

%% State (daemon pid/log of NerlnetRun.sh): $NERLNET_STATE_DIR, else
%% ${XDG_STATE_HOME:-~/.local/state}/nerlnet.
-spec state_dir() -> string().
state_dir() ->
    case nerl_paths_env("NERLNET_STATE_DIR") of
        false ->
            case nerl_paths_env("XDG_STATE_HOME") of
                "/" ++ _ = Xdg -> filename:join(Xdg, "nerlnet");
                _ -> filename:join([nerl_paths_user_home(), ".local", "state", "nerlnet"])
            end;
        Dir -> Dir
    end.

%% User settings and install registry: $NERLNET_USER_DIR, else ~/.nerlnet.
-spec user_dir() -> string().
user_dir() ->
    case nerl_paths_env("NERLNET_USER_DIR") of
        false -> filename:join(nerl_paths_user_home(), ".nerlnet");
        Dir -> Dir
    end.

%% environment variable, false when unset or blank
nerl_paths_env(Name) ->
    case os:getenv(Name) of
        false -> false;
        Value ->
            case string:trim(Value) of
                "" -> false;
                Trimmed -> Trimmed
            end
    end.

nerl_paths_user_home() ->
    case nerl_paths_env("HOME") of
        false -> "/";
        Home -> Home
    end.

nerl_paths_ancestor_home() ->
    case code:which(?MODULE) of
        Beam when is_list(Beam) -> nerl_paths_find_marker(filename:dirname(filename:absname(Beam)));
        _ -> error % non_existing, cover_compiled, preloaded
    end.

nerl_paths_find_marker(Dir) ->
    case filelib:is_regular(filename:join(Dir, ?NERL_PATHS_HOME_MARKER)) of
        true -> {ok, Dir};
        false ->
            case filename:dirname(Dir) of
                Dir -> error;
                Parent -> nerl_paths_find_marker(Parent)
            end
    end.

nerl_paths_install_conf_home() ->
    Conf = filename:join(user_dir(), ?NERL_PATHS_INSTALL_CONF),
    case file:read_file(Conf) of
        {ok, Bin} ->
            case nerl_paths_conf_value(Bin, "NERLNET_HOME") of
                {ok, Home} ->
                    case filelib:is_dir(Home) of
                        true -> {ok, Home};
                        false -> {error, lists:flatten(io_lib:format(
                                   "Nerlnet home ~ts recorded in ~ts does not exist (checkout moved or deleted): "
                                   "re-run NerlnetInstall.sh from the checkout or set NERLNET_HOME", [Home, Conf]))}
                    end;
                error -> {error, ?NERL_PATHS_HOME_HELP ++ " (" ++ Conf ++ " has no NERLNET_HOME)"}
            end;
        {error, _} -> {error, ?NERL_PATHS_HOME_HELP}
    end.

%% value of Key in key=value lines (comments and blank lines ignored; the
%% value may be quoted); the last assignment wins like in a shell
nerl_paths_conf_value(Bin, Key) ->
    Text = case unicode:characters_to_list(Bin) of
               Chars when is_list(Chars) -> Chars;
               _ -> binary_to_list(Bin)
           end,
    Lines = string:split(Text, "\n", all),
    Values = [nerl_paths_unquote(string:trim(Value))
              || Line <- Lines,
                 [K, Value] <- [string:split(string:trim(Line), "=")],
                 string:trim(K) =:= Key],
    case [V || V <- Values, V =/= ""] of
        [] -> error;
        Found -> {ok, lists:last(Found)}
    end.

nerl_paths_unquote([$" | Rest]) -> string:trim(Rest, trailing, "\"");
nerl_paths_unquote([$' | Rest]) -> string:trim(Rest, trailing, "'");
nerl_paths_unquote(Value) -> Value.

-endif.
