%%% @doc
%%% Registry key lists of the Hex repositories that are verified with root
%%% keys. The key lists are stored in the global cache directory, per set of
%%% root keys and threshold, so a repository and its organization repositories
%%% share them. They are updated before a registry request when they are
%%% missing, expired or were updated more than a day ago, and after a registry
%%% file that doesn't verify with them, at most once per run.
-module(rebar_hex_key_lists).

-export([config/2,
         refresh/2,
         format_error/1]).

-include("rebar.hrl").

-define(MAX_AGE, 24 * 60 * 60).

%% @doc
%% Adds the stored key lists of the repository to `Config' as
%% `repo_key_lists', after updating them when they are missing, expired or
%% were updated more than a day ago. The key lists of an update in this run
%% are used for the rest of the run, also when they couldn't be stored, and an
%% update that left no usable key lists fails the rest of the run.
-spec config(rebar_hex_repos:repo(), rebar_state:t()) ->
    {ok, rebar_hex_repos:repo()} | {error, {key_lists, term()}}.
config(Config, State) ->
    case trust(Config) of
        undefined ->
            {ok, Config};
        Trust ->
            case get({?MODULE, updated, Trust}) of
                {ok, Entry} ->
                    {ok, with_key_lists(Config, Entry)};
                {error, _} = Error ->
                    Error;
                Updated ->
                    Stored = read(Trust, State),
                    case needs_update(Stored) andalso Updated =:= undefined of
                        true -> update(Config, Trust, Stored, State);
                        false -> {ok, with_key_lists(Config, Stored)}
                    end
            end
    end.

%% @doc
%% Updates the key lists of the repository after a registry file that didn't
%% verify with the ones in `Config'. Returns `error' when the repository has no
%% root keys or its key lists were updated in this run already.
-spec refresh(rebar_hex_repos:repo(), rebar_state:t()) ->
    {ok, rebar_hex_repos:repo()} | {error, {key_lists, term()}} | error.
refresh(Config, State) ->
    case trust(Config) of
        undefined ->
            error;
        Trust ->
            case updated(Trust) of
                true -> error;
                false -> update(Config, Trust, read(Trust, State), State)
            end
    end.

-spec format_error(term()) -> iolist().
format_error(key_list_unavailable) ->
    "key_list_unavailable, a key list couldn't be fetched";
format_error(untrusted_key_list) ->
    "untrusted_key_list, a key list isn't signed by a key that the root keys trust";
format_error(key_list_rollback) ->
    "key_list_rollback, a key list has a lower version than the stored one, than the "
    "lowest version set for the repository or than the intermediate key list accepts";
format_error(key_list_conflict) ->
    "key_list_conflict, a key list has the version of the stored one and other contents";
format_error({key_list_expired, ExpiresAt}) ->
    io_lib:format("key_list_expired, a key list expired at ~ts and the local time is ~ts. "
                  "A wrong clock on this machine causes the same error",
                  [format_time(ExpiresAt), format_time(now_seconds())]);
format_error({key_list_expiry_too_far, ExpiresAt}) ->
    io_lib:format("key_list_expiry_too_far, a key list expires at ~ts, later than a key list "
                  "can be valid from the local time ~ts. A wrong clock on this machine causes "
                  "the same error",
                  [format_time(ExpiresAt), format_time(now_seconds())]);
format_error(Reason) ->
    io_lib:format("~p", [Reason]).

%% The root keys and threshold of a repository whose registry files are
%% verified with root keys
trust(Config = #{repo_root_keys := RootKeys}) when is_list(RootKeys) ->
    case maps:get(repo_verify, Config, true) of
        true -> {lists:sort(RootKeys), maps:get(repo_root_threshold, Config, undefined)};
        false -> undefined
    end;
trust(_Config) ->
    undefined.

needs_update(undefined) ->
    true;
needs_update(#{updated_at := UpdatedAt, expires_at := ExpiresAt}) ->
    Now = now_seconds(),
    Now - UpdatedAt > ?MAX_AGE orelse ExpiresAt =< Now.

updated(Trust) ->
    get({?MODULE, updated, Trust}) =/= undefined.

update(Config, Trust, Stored, State) ->
    put({?MODULE, updated, Trust}, true),
    UpdatedAt = now_seconds(),
    case r3_hex_repo:update_key_lists(with_key_lists(Config, Stored)) of
        {ok, KeyLists, Info} ->
            maybe_drop_packages(Info, State),
            maybe_warn_retiring(Info, Config),
            Entry = KeyLists#{updated_at => UpdatedAt, expires_at => expires_at(KeyLists)},
            write(Trust, Entry, State),
            put({?MODULE, updated, Trust}, {ok, Entry}),
            {ok, with_key_lists(Config, Entry)};
        {error, Reason} ->
            case Stored of
                #{expires_at := ExpiresAt} when ExpiresAt > UpdatedAt ->
                    ?WARN("Failed to update the registry key lists of repo ~ts: ~ts. "
                          "Continuing with the stored key lists",
                          [repo_name(Config), format_error(Reason)]),
                    {ok, with_key_lists(Config, Stored)};
                _ ->
                    Error = {error, {key_lists, Reason}},
                    put({?MODULE, updated, Trust}, Error),
                    Error
            end
    end.

with_key_lists(Config, undefined) ->
    Config;
with_key_lists(Config, Entry) ->
    Config#{repo_key_lists => maps:with([intermediate, signing], Entry)}.

%% A key that is usable in the stored key lists was revoked, so the cached
%% package index, which may have entries that the key signed, is dropped. The
%% index is written before the key lists, so a run that fails later doesn't
%% leave the entries and the key lists that no longer report the revocation.
maybe_drop_packages(#{revoked := true}, State) ->
    ?DEBUG("A registry key was revoked, dropping the cached package index", []),
    rebar_packages:verify_table(State),
    true = ets:match_delete(?PACKAGE_TABLE, #package{key = {'_', '_', '_'}, _ = '_'}),
    {ok, RegistryDir} = rebar_packages:registry_dir(State),
    PackageIndex = filename:join(RegistryDir, ?INDEX_FILE),
    case ets:tab2file(?PACKAGE_TABLE, PackageIndex) of
        ok -> ok;
        {error, Error} -> ?WARN("Failed to update package index at ~p: ~p", [PackageIndex, Error])
    end;
maybe_drop_packages(_Info, _State) ->
    ok.

maybe_warn_retiring(#{root_keys_retiring := true, retires_at := RetiresAt}, Config) ->
    Retires = case RetiresAt of
                  undefined -> "";
                  _ -> [" and stop signing its key lists at ", format_time(RetiresAt)]
              end,
    ?WARN("The root keys that rebar3 has for repo ~ts are being retired~ts. "
          "Upgrade rebar3 to get the new root keys of the repo.",
          [repo_name(Config), Retires]);
maybe_warn_retiring(_Info, _Config) ->
    ok.

%% The lowest expiry time of the two lists, which hex_core verified
expires_at(#{intermediate := Intermediate, signing := Signing}) ->
    min(list_expires_at(Intermediate, 'IntermediateKeys'),
        list_expires_at(Signing, 'SigningKeys')).

list_expires_at(File, Message) ->
    {ok, Signed} = r3_hex_registry:gunzip(File, infinity),
    #{payload := Payload} = r3_hex_pb_signed:decode_msg(Signed, 'SignedKeys'),
    #{expires_at := ExpiresAt} = r3_hex_pb_signed:decode_msg(Payload, Message),
    ExpiresAt.

read(Trust, State) ->
    case file:read_file(path(Trust, State)) of
        {ok, Bin} ->
            try binary_to_term(Bin, [safe]) of
                Entry = #{intermediate := Intermediate, signing := Signing,
                          updated_at := UpdatedAt, expires_at := ExpiresAt}
                  when is_binary(Intermediate), is_binary(Signing),
                       is_integer(UpdatedAt), is_integer(ExpiresAt) ->
                    Entry;
                _ ->
                    undefined
            catch
                error:badarg -> undefined
            end;
        {error, _} ->
            undefined
    end.

write(Trust, Entry, State) ->
    Path = path(Trust, State),
    ok = filelib:ensure_dir(Path),
    case file:write_file(Path, term_to_binary(Entry)) of
        ok -> ok;
        {error, Error} -> ?WARN("Failed to store registry key lists at ~ts: ~p", [Path, Error])
    end.

path(Trust, State) ->
    {ok, RegistryDir} = rebar_packages:registry_dir(State),
    Hash = crypto:hash(sha256, term_to_binary(Trust, [deterministic])),
    Name = [io_lib:format("~2.16.0b", [Byte]) || <<Byte>> <= Hash],
    filename:join([RegistryDir, "key_lists", Name]).

%% Organization repos use the key lists of their parent repo
repo_name(#{repo_name := Name}) -> Name.

now_seconds() ->
    erlang:system_time(second).

format_time(Seconds) ->
    calendar:system_time_to_rfc3339(Seconds, [{offset, "Z"}]).
