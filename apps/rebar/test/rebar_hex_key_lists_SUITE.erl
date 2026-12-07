%% Test suite for the registry key lists of Hex repositories with root keys.
%% Registry files are served by the HTTP adapter in this module and verified
%% by the vendored hex_core.
-module(rebar_hex_key_lists_SUITE).
-compile(export_all).
-include_lib("common_test/include/ct.hrl").
-include_lib("eunit/include/eunit.hrl").
-include("rebar.hrl").

-define(HTTP, rebar_hex_key_lists_SUITE_http).
-define(REPO_URL, <<"http://repo.test">>).

all() -> [fetches_and_stores, uses_stored, updates_stale, uses_updated_when_not_stored,
          keeps_stored_on_failure,
          fails_without_stored, refresh_once_per_run, no_root_keys,
          revoked_drops_packages, update_package_refreshes].

init_per_suite(Config) ->
    application:start(meck),
    Config.

end_per_suite(_Config) ->
    application:stop(meck).

init_per_testcase(Name, Config) ->
    CacheRoot = filename:join([?config(priv_dir, Config), "cache", atom_to_list(Name)]),
    meck:new(rebar_dir, [passthrough]),
    meck:expect(rebar_dir, global_cache_dir, fun(_) -> CacheRoot end),
    ?HTTP = ets:new(?HTTP, [named_table, public, duplicate_bag]),
    Generate = fun() -> public_key:generate_key({namedCurve, secp256r1}) end,
    Keys = #{root => Generate(), intermediate => Generate(),
             signing => Generate(), other_signing => Generate()},
    [{keys, Keys}, {cache_root, CacheRoot} | Config].

end_per_testcase(_Name, _Config) ->
    ets:delete(?HTTP),
    (catch ets:delete(?PACKAGE_TABLE)),
    meck:unload().

fetches_and_stores(Config) ->
    Keys = ?config(keys, Config),
    KeyLists = serve_key_lists(3, Keys, [{signing, 'KEY_ACTIVE'}]),
    {ok, RepoConfig} = rebar_hex_key_lists:config(repo_config(Keys), rebar_state:new()),
    ?assertEqual(KeyLists, maps:get(repo_key_lists, RepoConfig)),
    ?assertEqual(2, key_list_requests()),
    ?assertMatch([_], stored_files(Config)).

uses_stored(Config) ->
    Keys = ?config(keys, Config),
    KeyLists = serve_key_lists(3, Keys, [{signing, 'KEY_ACTIVE'}]),
    {ok, _} = rebar_hex_key_lists:config(repo_config(Keys), rebar_state:new()),
    new_run(),
    {ok, RepoConfig} = rebar_hex_key_lists:config(repo_config(Keys), rebar_state:new()),
    ?assertEqual(KeyLists, maps:get(repo_key_lists, RepoConfig)),
    ?assertEqual(2, key_list_requests()).

updates_stale(Config) ->
    Keys = ?config(keys, Config),
    serve_key_lists(3, Keys, [{signing, 'KEY_ACTIVE'}]),
    {ok, _} = rebar_hex_key_lists:config(repo_config(Keys), rebar_state:new()),
    age_stored(Config, 25 * 60 * 60),
    KeyLists = serve_key_lists(4, Keys, [{signing, 'KEY_ACTIVE'}]),
    new_run(),
    {ok, RepoConfig} = rebar_hex_key_lists:config(repo_config(Keys), rebar_state:new()),
    ?assertEqual(KeyLists, maps:get(repo_key_lists, RepoConfig)),
    ?assertEqual(4, key_list_requests()).

uses_updated_when_not_stored(Config) ->
    Keys = ?config(keys, Config),
    serve_key_lists(3, Keys, [{signing, 'KEY_ACTIVE'}]),
    {ok, _} = rebar_hex_key_lists:config(repo_config(Keys), rebar_state:new()),
    %% A directory in place of the stored file fails reading and writing it
    [Path] = stored_files(Config),
    ok = file:delete(Path),
    ok = file:make_dir(Path),
    KeyLists = serve_key_lists(4, Keys, [{signing, 'KEY_ACTIVE'}]),
    new_run(),
    {ok, First} = rebar_hex_key_lists:config(repo_config(Keys), rebar_state:new()),
    {ok, Second} = rebar_hex_key_lists:config(repo_config(Keys), rebar_state:new()),
    ?assertEqual(KeyLists, maps:get(repo_key_lists, First)),
    ?assertEqual(KeyLists, maps:get(repo_key_lists, Second)),
    ?assertEqual(4, key_list_requests()).

keeps_stored_on_failure(Config) ->
    Keys = ?config(keys, Config),
    KeyLists = serve_key_lists(3, Keys, [{signing, 'KEY_ACTIVE'}]),
    {ok, _} = rebar_hex_key_lists:config(repo_config(Keys), rebar_state:new()),
    age_stored(Config, 25 * 60 * 60),
    serve(<<"/keys/intermediate">>, 500, <<>>),
    new_run(),
    {ok, RepoConfig} = rebar_hex_key_lists:config(repo_config(Keys), rebar_state:new()),
    ?assertEqual(KeyLists, maps:get(repo_key_lists, RepoConfig)).

fails_without_stored(Config) ->
    Keys = ?config(keys, Config),
    serve(<<"/keys/intermediate">>, 500, <<>>),
    ?assertEqual({error, {key_lists, key_list_unavailable}},
                 rebar_hex_key_lists:config(repo_config(Keys), rebar_state:new())),
    ?assertEqual([], stored_files(Config)),
    %% The rest of the run fails with the same error without another request
    ?assertEqual({error, {key_lists, key_list_unavailable}},
                 rebar_hex_key_lists:config(repo_config(Keys), rebar_state:new())),
    ?assertEqual(1, key_list_requests()).

refresh_once_per_run(Config) ->
    Keys = ?config(keys, Config),
    serve_key_lists(3, Keys, [{signing, 'KEY_ACTIVE'}]),
    {ok, _} = rebar_hex_key_lists:config(repo_config(Keys), rebar_state:new()),
    ?assertEqual(error, rebar_hex_key_lists:refresh(repo_config(Keys), rebar_state:new())),
    new_run(),
    KeyLists = serve_key_lists(4, Keys, [{signing, 'KEY_ACTIVE'}]),
    {ok, RepoConfig} = rebar_hex_key_lists:refresh(repo_config(Keys), rebar_state:new()),
    ?assertEqual(KeyLists, maps:get(repo_key_lists, RepoConfig)),
    ?assertEqual(error, rebar_hex_key_lists:refresh(repo_config(Keys), rebar_state:new())),
    ?assertEqual(4, key_list_requests()).

no_root_keys(Config) ->
    Keys = ?config(keys, Config),
    State = rebar_state:new(),
    PublicKeyRepo = (repo_config(Keys))#{repo_root_keys => undefined},
    ?assertEqual({ok, PublicKeyRepo}, rebar_hex_key_lists:config(PublicKeyRepo, State)),
    ?assertEqual(error, rebar_hex_key_lists:refresh(PublicKeyRepo, State)),
    Unverified = (repo_config(Keys))#{repo_verify => false},
    ?assertEqual({ok, Unverified}, rebar_hex_key_lists:config(Unverified, State)),
    ?assertEqual(0, key_list_requests()).

revoked_drops_packages(Config) ->
    Keys = ?config(keys, Config),
    State = rebar_state:new(),
    serve_key_lists(3, Keys, [{signing, 'KEY_ACTIVE'}]),
    {ok, _} = rebar_hex_key_lists:config(repo_config(Keys), State),
    rebar_packages:verify_table(State),
    true = ets:insert(?PACKAGE_TABLE, #package{key = {<<"pkg">>, {{1, 0, 0}, {[], []}}, <<"testrepo">>},
                                               dependencies = [], retired = false}),
    serve_key_lists(4, Keys, [{signing, 'KEY_REVOKED'}, {other_signing, 'KEY_ACTIVE'}]),
    new_run(),
    {ok, _} = rebar_hex_key_lists:refresh(repo_config(Keys), State),
    ?assertEqual([], ets:match_object(?PACKAGE_TABLE, #package{_ = '_'})),
    {ok, RegistryDir} = rebar_packages:registry_dir(State),
    true = ets:delete(?PACKAGE_TABLE),
    {ok, _} = ets:file2tab(filename:join(RegistryDir, ?INDEX_FILE)),
    ?assertEqual([], ets:match_object(?PACKAGE_TABLE, #package{_ = '_'})),
    ?assertMatch([_], ets:lookup(?PACKAGE_TABLE, package_index_version)).

update_package_refreshes(Config) ->
    #{other_signing := OtherSigning} = Keys = ?config(keys, Config),
    State = rebar_state:new(),
    serve_key_lists(3, Keys, [{signing, 'KEY_ACTIVE'}]),
    {ok, _} = rebar_hex_key_lists:config(repo_config(Keys), State),
    new_run(),
    serve_key_lists(4, Keys, [{signing, 'KEY_ACTIVE'}, {other_signing, 'KEY_ACTIVE'}]),
    Package = #{repository => <<"testrepo">>, name => <<"pkg">>,
                releases => [#{version => <<"1.0.0">>, inner_checksum => <<0:256>>,
                               outer_checksum => <<0:256>>, dependencies => []}]},
    serve(<<"/packages/pkg">>, 200, r3_hex_registry:build_package(Package, none, [OtherSigning])),
    ?assertEqual(ok, rebar_packages:update_package(<<"pkg">>, repo_config(Keys), State)),
    ?assertMatch([_], ets:match_object(?PACKAGE_TABLE,
                                       #package{key = {<<"pkg">>, '_', <<"testrepo">>}, _ = '_'})),
    ?assertEqual(4, key_list_requests()).

%% HTTP adapter

request(get, URI, _Headers, _Body, _AdapterConfig) ->
    ets:insert(?HTTP, {request, URI}),
    case ets:lookup(?HTTP, {response, URI}) of
        [{_, {Status, Body}}] -> {ok, {Status, #{}, Body}};
        [] -> {ok, {404, #{}, <<>>}}
    end.

serve(Path, Status, Body) ->
    URI = <<?REPO_URL/binary, Path/binary>>,
    ets:delete(?HTTP, {response, URI}),
    ets:insert(?HTTP, {{response, URI}, {Status, Body}}).

key_list_requests() ->
    length([URI || {request, URI} <- ets:tab2list(?HTTP),
                   binary:match(URI, <<"/keys/">>) =/= nomatch]).

%% Helpers

repo_config(#{root := Root}) ->
    (r3_hex_core:default_config())#{
        name => <<"testrepo">>,
        repo_name => <<"testrepo">>,
        repo_url => ?REPO_URL,
        repo_root_keys => [public_key:pem_encode([{'SubjectPublicKeyInfo',
                                                   r3_hex_registry:public_key_der(Root),
                                                   not_encrypted}])],
        repo_root_threshold => 1,
        http_adapter => {?MODULE, #{}},
        cli_auth_callbacks => rebar_hex_auth:make_callbacks(rebar_state:new())
    }.

serve_key_lists(Version, Keys = #{root := Root, intermediate := Intermediate}, SigningKeys) ->
    ExpiresAt = erlang:system_time(second) + 24 * 60 * 60,
    KeyLists = #{
        intermediate => r3_hex_registry:build_intermediate_keys(
                          #{version => Version, expires_at => ExpiresAt,
                            intermediate_keys => [key(Intermediate, 'KEY_ACTIVE')],
                            root_keys => [key(Root, 'KEY_ACTIVE')]},
                          [Root]),
        signing => r3_hex_registry:build_signing_keys(
                     #{version => Version, expires_at => ExpiresAt,
                       signing_keys => [key(maps:get(Name, Keys), Status)
                                        || {Name, Status} <- SigningKeys],
                       freshness_keys => []},
                     [Intermediate])
    },
    serve(<<"/keys/intermediate">>, 200, maps:get(intermediate, KeyLists)),
    serve(<<"/keys/signing">>, 200, maps:get(signing, KeyLists)),
    KeyLists.

key(Key, Status) ->
    PublicKey = r3_hex_registry:public_key_der(Key),
    {ok, Algorithm} = r3_hex_registry:public_key_algorithm(PublicKey),
    #{algorithm => Algorithm, public_key => PublicKey, status => Status}.

%% A new rebar3 run doesn't know which key lists the last one updated
new_run() ->
    [erase(Key) || {Key = {rebar_hex_key_lists, updated, _}, _} <- get()],
    ok.

stored_files(Config) ->
    filelib:wildcard(filename:join([?config(cache_root, Config), "hex", "key_lists", "*"])).

age_stored(Config, Seconds) ->
    [Path] = stored_files(Config),
    {ok, Bin} = file:read_file(Path),
    Entry = #{updated_at := UpdatedAt} = binary_to_term(Bin),
    ok = file:write_file(Path, term_to_binary(Entry#{updated_at := UpdatedAt - Seconds})).
