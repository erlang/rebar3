-module(rebar_packages).

-export([get/2
        ,get_all_names/1
        ,registry_dir/1
        ,package_dir/2
        ,find_highest_matching/5
        ,verify_table/1
        ,format_error/1
        ,format_tarball_error/1
        ,update_package/3
        ,resolve_version/6]).

-ifdef(TEST).
-export([new_package_table/0, find_highest_matching_/5, parse_deps/1,
         requirements_to_deps/1]).
-endif.

-export_type([package/0]).

-include("rebar.hrl").
-include_lib("providers/include/providers.hrl").

-type pkg_name() :: binary() | atom().
-type vsn() :: binary().
-type package() :: pkg_name() | {pkg_name(), vsn()}.

format_error({missing_package, Name, Vsn}) ->
    io_lib:format("Package not found in any repo: ~ts ~ts", [rebar_utils:to_binary(Name),
                                                             rebar_utils:to_binary(Vsn)]);
format_error({missing_package, Pkg}) ->
    io_lib:format("Package not found in any repo: ~p", [Pkg]).

-spec get(rebar_hex_repos:repo(), binary()) -> {ok, map()} | {error, term()}.
get(Config, Name) ->
    handle_get_result(r3_hex_cli_auth:with_api(
        read,
        get_package_repo_config(Config),
        fun(AuthConfig) ->
            r3_hex_api_package:get(AuthConfig, Name)
        end,
        [{optional, true}]
    )).

handle_get_result(Result) ->
    try Result of
        {ok, {200, _Headers, PkgInfo}} ->
            {ok, PkgInfo};
        {ok, {404, _, _}} ->
            {error, not_found};
        Error ->
            ?DEBUG("Hex api request failed: ~p", [Error]),
            {error, unknown}
    catch
        error:{badmatch, {error, {failed_connect, _}}} ->
            {error, failed_to_connect};
        _:Exception ->
            ?DEBUG("hex_api_package:get failed: ~p", [Exception]),
            {error, unknown}
    end.


-spec get_all_names(rebar_state:t()) -> [binary()].
get_all_names(State) ->
    verify_table(State),
    lists:usort(ets:select(?PACKAGE_TABLE, [{#package{key={'$1', '_', '_'},
                                                      _='_'},
                                             [], ['$1']}])).

-spec get_package_versions(unicode:unicode_binary(), boolean(),
                           unicode:unicode_binary(),
                           ets:tid(), rebar_state:t()) -> [vsn()].
get_package_versions(Dep, AllowPreRelease, Repo, Table, State) ->
    ?MODULE:verify_table(State),
    AllowPreRelease2 = rebar_state:get(State, deps_allow_prerelease, false)
        orelse AllowPreRelease,
    ets:select(Table, [{#package{key={Dep, {'$1', '$2'}, Repo},
                                 _='_'},
                        [{'==', '$2', {{[],[]}}} || not AllowPreRelease2], [{{'$1', '$2'}}]}]).

-spec get_package(unicode:unicode_binary(), unicode:unicode_binary(),
                  binary() | undefined | '_',
                  [unicode:unicode_binary()] | ['_'], ets:tab(), rebar_state:t())
                 -> {ok, #package{}} | not_found.
get_package(Dep, Vsn, undefined, Repos, Table, State) ->
    get_package(Dep, Vsn, '_', Repos, Table, State);
get_package(Dep, Vsn, Hash, Repos, Table, State) ->
    ?MODULE:verify_table(State),
    case rebar_semver:parse_version(Vsn) of
        {ok, Parsed} ->
            MatchingPackages = ets:select(Table, [{#package{key={Dep, Parsed, Repo},
                                            _='_'}, [], ['$_']} || Repo <- Repos]),
            PackagesWithProperHash = lists:filter(
                fun(#package{key = {_Dep, _Vsn, Repo}, outer_checksum = PkgChecksum}) ->
                    if (PkgChecksum =/= Hash) andalso (Hash =/= '_') ->
                        %% Vsn may be a parsed version, which ~ts can't print
                        ?WARN("Checksum mismatch for package ~ts-~ts from repo ~ts",
                              [Dep, rebar_semver:format(Parsed), Repo]),
                        false;
                    true ->
                        true
                    end
                end, MatchingPackages
            ),
            case PackagesWithProperHash of
                %% have to allow multiple matches in the list for cases that Repo is `_`
                [Package | _] ->
                    {ok, Package};
                [] ->
                    not_found
            end;
            
        _ ->
            not_found
    end.

new_package_table() ->
    ?PACKAGE_TABLE = ets:new(?PACKAGE_TABLE, [named_table, public, ordered_set, {keypos, 2}]),
    ets:insert(?PACKAGE_TABLE, {?PACKAGE_INDEX_VERSION, package_index_version}).

load_and_verify_version(State) ->
    {ok, RegistryDir} = registry_dir(State),
    case ets:file2tab(filename:join(RegistryDir, ?INDEX_FILE)) of
        {ok, _} ->
            case ets:lookup_element(?PACKAGE_TABLE, package_index_version, 1) of
                ?PACKAGE_INDEX_VERSION ->
                    true;
                V ->
                    %% no reason to confuse the user since we just start fresh and they
                    %% shouldn't notice, so log as a debug message only
                    ?DEBUG("Package index version mismatch. Current version ~p, this rebar3 expecting ~p",
                           [V, ?PACKAGE_INDEX_VERSION]),
                    (catch ets:delete(?PACKAGE_TABLE)),
                    new_package_table()
            end;
        _ ->
            new_package_table()
    end.

handle_missing_package(PkgKey, Repo, State, Fun) ->
    Name =
        case PkgKey of
            {N, Vsn, _Repo} ->
                ?DEBUG("Package ~ts-~ts not found. Fetching registry updates for "
                       "package and trying again...", [N, Vsn]),
                N;
            _ ->
                ?DEBUG("Package ~p not found. Fetching registry updates for "
                       "package and trying again...", [PkgKey]),
                PkgKey
        end,

    update_package(Name, Repo, State),
    try
        Fun(State)
    catch
        _:_ ->
            %% Even after an update the package is still missing, time to error out
            throw(?PRV_ERROR({missing_package, PkgKey}))
    end.

registry_dir(State) ->
    CacheDir = rebar_dir:global_cache_dir(rebar_state:opts(State)),
    RegistryDir = filename:join([CacheDir, "hex"]),
    case filelib:ensure_dir(filename:join(RegistryDir, "placeholder")) of
        ok -> ok;
        {error, Posix} when Posix == eaccess; Posix == enoent ->
            ?ABORT("Could not write to ~p. Please ensure the path is writeable.",
                   [RegistryDir])
    end,
    {ok, RegistryDir}.

-spec package_dir(rebar_hex_repos:repo(), rebar_state:t()) -> {ok, file:filename_all()}.
package_dir(Repo, State) ->
    {ok, RegistryDir} = registry_dir(State),
    RepoName = maps:get(name, Repo),
    PackageDir = filename:join([RegistryDir, rebar_utils:to_list(RepoName), "packages"]),
    ok = filelib:ensure_dir(filename:join(PackageDir, "placeholder")),
    {ok, PackageDir}.


%% Hex supports use of ~> to specify the version required for a dependency.
%% Since rebar3 requires exact versions to choose from we find the highest
%% available version of the dep that passes the constraint.

%% `~>` will never include pre-release versions of its upper bound.
%% It can also be used to set an upper bound on only the major
%% version part. See the table below for `~>` requirements and
%% their corresponding translation.
%% `~>` | Translation
%% :------------- | :---------------------
%% `~> 2.0.0` | `>= 2.0.0 and < 2.1.0`
%% `~> 2.1.2` | `>= 2.1.2 and < 2.2.0`
%% `~> 2.1.3-dev` | `>= 2.1.3-dev and < 2.2.0`
%% `~> 2.0` | `>= 2.0.0 and < 3.0.0`
%% `~> 2.1` | `>= 2.1.0 and < 3.0.0`
find_highest_matching(Dep, DepVsn, Repo, Table, State) ->
    case find_highest_matching_(Dep, DepVsn, Repo, Table, State) of
        none ->
            handle_missing_package(Dep, Repo, State,
                                   fun(State1) ->
                                       find_highest_matching_(Dep, DepVsn, Repo, Table, State1)
                                   end);
        Result ->
            Result
    end.

find_highest_matching_(Dep, DepVsn, #{name := Repo}, Table, State) when is_tuple(DepVsn) ->
    find_highest_matching_(Dep, rebar_semver:format(DepVsn), Repo, Table, State);
find_highest_matching_(Dep, DepVsn, #{name := Repo}, Table, State) when is_binary(DepVsn) ->
    case rebar_semver:parse_version(DepVsn) of
        {ok, _} ->
            resolve_version_(Dep, <<"~> "/utf8, DepVsn/binary>>, Repo, Table, State);
            
        {error, _} ->
            resolve_version_(Dep, DepVsn, Repo, Table, State)
    end.

verify_table(State) ->
    ets:info(?PACKAGE_TABLE, named_table) =:= true orelse load_and_verify_version(State).

%% Filter out optional dependencies. Rebar3 does not support optional
%% dependencies, so we simply ignore them. For full parity with Mix, we would
%% need to check if the dependency is included elsewhere (even transitively)
%% without the optional flag, and only exclude it if all references are
%% optional.
parse_deps(Deps) ->
    [{maps:get(app, D, Name), {pkg, Name, Constraint, undefined, undefined}}
     || D=#{package := Name,
            requirement := Constraint} <- Deps,
        not maps:get(optional, D, false)].

parse_checksum(<<Checksum:256/big-unsigned>>) ->
    list_to_binary(
      rebar_string:uppercase(
        lists:flatten(io_lib:format("~64.16.0b", [Checksum]))));
parse_checksum(Checksum) ->
    Checksum.

update_package(Name, RepoConfig, State) ->
    ?MODULE:verify_table(State),
    case rebar_state:get(State, offline, false) of
        true ->
            update_package_offline(rebar_utils:to_binary(Name), RepoConfig, State);
        false ->
            update_package_online(Name, RepoConfig, State)
    end.

update_package_online(Name, RepoConfig=#{name := Repo}, State) ->
    ?DEBUG("Getting definition for package ~ts from repo ~ts",
           [Name, rebar_hex_repos:format_repo(RepoConfig)]),
    try get_package_verified(Name, get_package_repo_config(RepoConfig), State) of
        {ok, {200, _Headers, Package}} ->
            #{releases := Releases} = Package,
            _ = insert_releases(Name, Releases, Repo, ?PACKAGE_TABLE),
            {ok, RegistryDir} = rebar_packages:registry_dir(State),
            PackageIndex = filename:join(RegistryDir, ?INDEX_FILE),
            case ets:tab2file(?PACKAGE_TABLE, PackageIndex) of
                ok -> ok;
                {error, Error} ->
                    ?WARN("Failed to update package index at ~p: ~p", [PackageIndex, Error])
            end;
        {error, unverified} ->
            ?WARN(unverified_repo_message(), [Repo]),
            fail;
        {error, {key_lists, Reason}} ->
            ?WARN("Failed to update package ~ts from repo ~ts, the registry key lists of the "
                  "repo couldn't be updated: ~ts",
                  [Name, Repo, rebar_hex_key_lists:format_error(Reason)]),
            fail;
        {error, Reason} when Reason =:= untrusted_signature;
                             Reason =:= untrusted_freshness;
                             is_tuple(Reason), element(1, Reason) =:= freshness_expired ->
            ?WARN("Failed to update package ~ts from repo ~ts: ~ts",
                  [Name, Repo, format_registry_error(Reason)]),
            fail;
        Error ->
            ?DEBUG("Hex get_package request failed: ~p", [Error]),
            %% TODO: add better log message. r3_hex_core should export a format_error
            ?WARN("Failed to update package ~ts from repo ~ts", [Name, Repo]),
            fail
    catch
        _:Exception ->
            ?DEBUG("hex_repo:get_package failed for package ~p: ~p", [Name, Exception]),
            fail
    end.

%% A registry file that doesn't verify with the stored key lists is fetched
%% again after the key lists are updated
get_package_verified(Name, Config, State) ->
    case rebar_hex_key_lists:config(Config, State) of
        {ok, Config1} ->
            case fetch_package(Name, Config1) of
                {error, Reason} = Error when Reason =:= untrusted_signature;
                                             Reason =:= untrusted_freshness ->
                    case rebar_hex_key_lists:refresh(Config, State) of
                        {ok, Config2} -> fetch_package(Name, Config2);
                        {error, _} = KeyListsError -> KeyListsError;
                        error -> Error
                    end;
                Result ->
                    Result
            end;
        {error, _} = Error ->
            Error
    end.

fetch_package(Name, Config) ->
    r3_hex_cli_auth:with_repo(Config, fun(AuthConfig) ->
        r3_hex_repo:get_package(AuthConfig, Name)
    end).

format_registry_error(untrusted_signature) ->
    "untrusted_signature, the registry file isn't signed by a key from the key lists of the "
    "repo. A proxy or mirror that changes the file or doesn't serve the key lists of the "
    "repo causes this";
format_registry_error(untrusted_freshness) ->
    "untrusted_freshness, the response has no freshness header that a freshness key of the "
    "repo signed for this registry file. A proxy or mirror that serves an old registry file "
    "or doesn't pass on the freshness header causes this";
format_registry_error({freshness_expired, ExpiresAt}) ->
    io_lib:format("freshness_expired, the freshness header of the response expired at ~ts "
                  "and the local time is ~ts. A wrong clock on this machine causes the same "
                  "error",
                  [calendar:system_time_to_rfc3339(ExpiresAt, [{offset, "Z"}]),
                   calendar:system_time_to_rfc3339(erlang:system_time(second),
                                                   [{offset, "Z"}])]).

%% In offline mode the registry can't be asked, so the releases of a package
%% are taken from its tarballs in the local package cache instead. A tarball's
%% metadata holds the version and requirements, the data Hex builds its
%% registry from, and the checksums are computed from the tarball itself. This
%% way builds without network access only need the (versioned, immutable)
%% tarballs from https://repo.hex.pm/tarballs/, not a copy of the registry.
%%
%% Releases already known, e.g. from the package index of an earlier online
%% run, are kept as they are, and nothing is written to the package index: it
%% only ever holds data from the registry.
update_package_offline(Name, RepoConfig=#{name := Repo}, State) ->
    case offline_package_dir(RepoConfig, State) of
        {ok, PackageDir} ->
            Files = case file:list_dir(PackageDir) of
                        {ok, Fs} -> Fs;
                        {error, _} -> []
                    end,
            case [Package || File <- Files,
                             {ok, Package} <- [cached_release(Name, Repo, PackageDir, File)]] of
                [] ->
                    ?WARN("Package ~ts was not found in the local package cache (~ts) "
                          "and offline mode is enabled", [Name, PackageDir]),
                    fail;
                Packages ->
                    _ = [ets:insert_new(?PACKAGE_TABLE, Package) || Package <- Packages],
                    ok
            end;
        none ->
            fail
    end.

%% Offline, a package directory that can't be created (e.g. in a read-only
%% cache) has no tarballs to offer.
offline_package_dir(RepoConfig, State) ->
    try ?MODULE:package_dir(RepoConfig, State)
    catch
        error:{badmatch, {error, Reason}} ->
            ?DEBUG("No package cache for repo ~ts: ~ts",
                   [maps:get(name, RepoConfig), file:format_error(Reason)]),
            none
    end.

%% Returns the release in `File' if it is a valid tarball of package `Name'.
%% Tarballs are cached as <name>-<version>.tar and Hex package names can't
%% contain a "-", so the prefix check doesn't match other packages.
cached_release(Name, Repo, PackageDir, File) ->
    Prefix = binary_to_list(Name) ++ "-",
    case is_list(File) andalso lists:prefix(Prefix, File)
         andalso filename:extension(File) =:= ".tar" of
        false ->
            skip;
        true ->
            Vsn = unicode:characters_to_binary(
                    lists:nthtail(length(Prefix), filename:rootname(File))),
            Path = filename:join(PackageDir, File),
            case unpack_cached(Path) of
                {ok, #{metadata := Metadata = #{<<"version">> := Vsn},
                       inner_checksum := InnerChecksum,
                       outer_checksum := OuterChecksum}} ->
                    case {maps:get(<<"name">>, Metadata, Name),
                          rebar_semver:parse_version(Vsn)} of
                        {Name, {ok, Parsed}} ->
                            ?DEBUG("Offline mode, using cached package ~ts", [Path]),
                            Requirements = maps:get(<<"requirements">>, Metadata, #{}),
                            {ok, #package{key={Name, Parsed, Repo},
                                          inner_checksum=parse_checksum(InnerChecksum),
                                          outer_checksum=parse_checksum(OuterChecksum),
                                          retired=false,
                                          dependencies=parse_deps(requirements_to_deps(Requirements))}};
                        _ ->
                            ?DEBUG("Ignoring ~ts: not package ~ts-~ts", [Path, Name, Vsn]),
                            skip
                    end;
                {ok, _} ->
                    ?DEBUG("Ignoring ~ts: not package ~ts-~ts", [Path, Name, Vsn]),
                    skip;
                {error, Reason} ->
                    ?WARN("Ignoring invalid package tarball ~ts: ~ts",
                          [Path, format_tarball_error(Reason)]),
                    skip
            end
    end.

unpack_cached(Path) ->
    try r3_hex_tarball:unpack({file, Path}, none)
    catch
        %% e.g. a directory, or a file that can't be read
        error:{badmatch, {error, Reason}} -> {error, {unreadable, Reason}}
    end.

%% Formats the reason r3_hex_tarball:unpack/2 failed for.
-spec format_tarball_error(term()) -> unicode:chardata().
format_tarball_error({unreadable, Reason}) ->
    file:format_error(Reason);
format_tarball_error(Reason) ->
    try r3_hex_tarball:format_error(Reason)
    catch error:function_clause -> io_lib:format("~p", [Reason])
    end.

%% Turns the requirements of a tarball's metadata into dependencies in the form
%% the registry returns them, for parse_deps/1.
requirements_to_deps(Requirements) when is_map(Requirements) ->
    [maps:merge(#{package => Package,
                  requirement => Requirement,
                  optional => maps:get(<<"optional">>, Requirement0, false)},
                case Requirement0 of
                    #{<<"app">> := App} -> #{app => App};
                    _ -> #{}
                end)
     || {Package, Requirement0 = #{<<"requirement">> := Requirement}}
            <- maps:to_list(Requirements)];
requirements_to_deps(_) ->
    [].

get_package_repo_config(RepoConfig=#{mirror_of := _}) ->
    get_package_repo_config(maps:remove(mirror_of, RepoConfig));
get_package_repo_config(RepoConfig=#{name := _}) ->
    get_package_repo_config(maps:remove(name, RepoConfig));
get_package_repo_config(RepoConfig=#{parent := _}) ->
    get_package_repo_config(maps:remove(parent, RepoConfig));
get_package_repo_config(RepoConfig) ->
    RepoConfig.

unverified_repo_message() ->
    "The registry repository ~ts uses a record format that has been deprecated for "
    "security reasons. The repository should be updated in order to be safer. "
    "You can disable this check by setting REBAR_NO_VERIFY_REPO_ORIGIN=1".

insert_releases(_, [], _, _) -> nil;
insert_releases(Name, [Release|Releases], Repo, Table) ->
    #{
        inner_checksum := InnerChecksum,
        outer_checksum := OuterChecksum,
        version := Version,
        dependencies := Dependencies
    } = Release,
    {ok, Parsed} = rebar_semver:parse_version(Version),
    Package = #package{
        key={Name, Parsed, Repo},
        inner_checksum=parse_checksum(InnerChecksum),
        outer_checksum=parse_checksum(OuterChecksum),
        retired=maps:get(retired, Release, false),
        dependencies=parse_deps(Dependencies)
    },
    true = ets:insert(Table, Package),
    insert_releases(Name, Releases, Repo, Table).

-spec resolve_version(unicode:unicode_binary(), unicode:unicode_binary() | undefined,
                      binary() | undefined,
                      binary() | undefined,
                      ets:tab(), rebar_state:t())
                     -> {error, {invalid_vsn, unicode:unicode_binary()}} |
                        not_found |
                        {ok, #package{}, map()}.
%% if checksum is defined search for any matching repo matching pkg-vsn and checksum
resolve_version(Dep, DepVsn, _OldHash, Hash, HexRegistry, State) when is_binary(Hash) ->
    Resources = rebar_state:resources(State),
    #{repos := RepoConfigs} = rebar_resource_v2:find_resource_state(pkg, Resources),
    RepoNames = [RepoName || #{name := RepoName} <- RepoConfigs],

    %% allow retired packages when we have a checksum
    case get_package(Dep, DepVsn, Hash, RepoNames, HexRegistry, State) of
        {ok, Package=#package{key={_, _, RepoName}}} ->
            {ok, RepoConfig} = rebar_hex_repos:get_repo_config(RepoName, RepoConfigs),
            {ok, Package, RepoConfig};
        _ ->
            resolve_version_no_package(Dep, DepVsn, Hash, HexRegistry, State)
    end;

resolve_version(Dep, DepVsn, _OldHash, Hash, HexRegistry, State) ->
    resolve_version_no_package(Dep, DepVsn, Hash, HexRegistry, State).

resolve_version_no_package(Dep, DepVsn, Hash, HexRegistry, State) ->
    case rebar_semver:parse_constraint(DepVsn) of
        {ok, _} ->
            %% Offline, prefer a release whose tarball is in the cache: the
            %% index may also list releases from earlier online runs.
            Offline = rebar_state:get(State, offline, false),
            Fun = resolve_in_repo(Dep, DepVsn, Hash, HexRegistry, State, Offline),
            case handle_missing_no_exception(Fun, Dep, State) of
                not_found when Offline ->
                    %% None is cached, but an app that is already installed
                    %% can still match a release in the index.
                    Resources = rebar_state:resources(State),
                    #{repos := RepoConfigs} = rebar_resource_v2:find_resource_state(pkg, Resources),
                    check_all_repos(resolve_in_repo(Dep, DepVsn, Hash, HexRegistry, State, false),
                                    RepoConfigs);
                Result ->
                    Result
            end;
        
        Error ->
            Error
    end.

resolve_in_repo(Dep, DepVsn, Hash, HexRegistry, State, CachedOnly) ->
    fun(Repo) ->
        case resolve_version_(Dep, DepVsn, Repo, HexRegistry, State, CachedOnly) of
            none ->
                not_found;
            {ok, Vsn} ->
                get_package(Dep, Vsn, Hash, [Repo], HexRegistry, State)
        end
    end.

    
check_all_repos(Fun, RepoConfigs) ->
    ec_lists:search(fun(#{name := R}) ->
                            Fun(R)
                    end, RepoConfigs).

handle_missing_no_exception(Fun, Dep, State) ->
    Resources = rebar_state:resources(State),
    #{repos := RepoConfigs} = rebar_resource_v2:find_resource_state(pkg, Resources),

    %% first check all repos in order for a local match
    %% if none is found then we step through checking after updating the repo registry
    case check_all_repos(Fun, RepoConfigs) of
        not_found ->
            ec_lists:search(fun(Config=#{name := R}) ->
                                    case ?MODULE:update_package(Dep, Config, State) of
                                        ok ->
                                            Fun(R);
                                        _ ->
                                            not_found
                                    end
                            end, RepoConfigs);
        Result ->
            Result
    end.

resolve_version_(Dep, Constraint, Repo, HexRegistry, State) ->
    resolve_version_(Dep, Constraint, Repo, HexRegistry, State, false).

resolve_version_(Dep, Constraint, Repo, HexRegistry, State, CachedOnly) ->
    case rebar_semver:parse_constraint(Constraint) of
        {ok, Match} ->
            AllowPreRelease = rebar_semver:is_prerelease_or_build(Constraint),
            AllVersions = get_package_versions(Dep, AllowPreRelease, Repo, HexRegistry, State),
            Versions = case CachedOnly of
                           true -> cached_versions(Dep, Repo, AllVersions, State);
                           false -> AllVersions
                       end,
            resolve_version_loop(Match, Versions, none);
    
        Error ->
            Error
    end.
    
%% The versions whose tarball is in the repo's package cache.
cached_versions(Dep, Repo, Versions, State) ->
    {ok, RepoConfig} = rebar_hex_repos:get_repo_config(Repo, State),
    case offline_package_dir(RepoConfig, State) of
        {ok, PackageDir} ->
            [Vsn || Vsn <- Versions,
                    filelib:is_regular(
                      filename:join(PackageDir, <<Dep/binary, "-",
                                                  (rebar_semver:format(Vsn))/binary,
                                                  ".tar">>))];
        none ->
            []
    end.

resolve_version_loop(_Constraint, [], none) -> none;
resolve_version_loop(_Constraint, [], BestMatch) -> {ok, BestMatch};
resolve_version_loop(Constraint, [Vsn|R], none) ->
    case rebar_semver:match(Vsn, Constraint) of
        true -> resolve_version_loop(Constraint, R, Vsn);
        _ -> resolve_version_loop(Constraint, R, none)
    end;
resolve_version_loop(Constraint, [Vsn|R], BestMatch) ->
    case rebar_semver:match(Vsn, Constraint) of
        true ->
            case rebar_semver:cmp(Vsn, BestMatch) of
                gt -> resolve_version_loop(Constraint, R, Vsn);
                _ -> resolve_version_loop(Constraint, R, BestMatch)
            end;
        _ -> resolve_version_loop(Constraint, R, BestMatch)
    end.
