%% Vendored from hex_core v0.22.0, do not edit manually

%% @doc
%% Repo API.
-module(r3_hex_repo).
-export([
    get_names/1,
    get_versions/1,
    get_package/2,
    get_policy/2,
    get_tarball/3,
    get_tarball_to_file/4,
    get_docs/3,
    get_docs_to_file/4,
    get_public_key/1,
    update_key_lists/1,
    get_hex_installs/1,
    fingerprint/1,
    fingerprint_equal/2
]).

-define(FRESHNESS_HEADER, <<"x-hex-freshness">>).
-define(PAYLOAD_HASH_HEADER, <<"x-hex-payload-hash">>).
-define(FRESHNESS_EXPIRES_HEADER, <<"x-hex-freshness-expires">>).

%%====================================================================
%% API functions
%%====================================================================

%% @doc
%% Gets names resource from the repository.
%%
%% Examples:
%%
%% ```
%% > Config = (r3_hex_core:default_config())#{repo_key_lists => KeyLists},
%% > r3_hex_repo:get_names(Config).
%% {ok,{200, ...,
%%      #{packages => [
%%            #{name => <<"package1">>},
%%            #{name => <<"package2">>},
%%            ...]}}}
%% '''
%% @end
get_names(Config) when is_map(Config) ->
    Decoder = fun(Data) ->
        r3_hex_registry:decode_names(Data, verify_repo(Config))
    end,
    get_protobuf(Config, names, ["names"], Decoder).

%% @doc
%% Gets versions resource from the repository.
%%
%% Examples:
%%
%% ```
%% > r3_hex_repo:get_versions(Config).
%% {ok, {200, ...,
%%       #{packages => [
%%             #{name => <<"package1">>, retired => [],
%%               versions => [<<"1.0.0">>]},
%%             #{name => <<"package2">>, retired => [<<"0.5.0>>"],
%%               versions => [<<"0.5.0">>, <<"1.0.0">>]},
%%             ...]}}}
%% '''
%% @end
get_versions(Config) when is_map(Config) ->
    Decoder = fun(Data) ->
        r3_hex_registry:decode_versions(Data, verify_repo(Config))
    end,
    get_protobuf(Config, versions, ["versions"], Decoder).

%% @doc
%% Gets package resource from the repository.
%%
%% Examples:
%%
%% ```
%% > Config = (r3_hex_core:default_config())#{repo_key_lists => KeyLists},
%% > r3_hex_repo:get_package(Config, <<"package1">>).
%% {ok, {200, ...,
%%       #{name => <<"package1">>,
%%         releases => [
%%             #{checksum => ..., version => <<"0.5.0">>, dependencies => []},
%%             #{checksum => ..., version => <<"1.0.0">>, dependencies => [
%%                   #{package => <<"package2">>, optional => true, requirement => <<"~> 0.1">>}
%%             ]},
%%     ]}}}
%% '''
%% @end
get_package(Config, Name) when is_binary(Name) and is_map(Config) ->
    Verify = maps:get(repo_verify_origin, Config, true),
    Decoder = fun(Data) ->
        case Verify of
            true -> r3_hex_registry:decode_package(Data, repo_name(Config), Name);
            false -> r3_hex_registry:decode_package(Data, no_verify, no_verify)
        end
    end,
    get_protobuf(Config, package, ["packages", Name], Decoder).

%% @doc
%% Gets policy resource from the repository.
%%
%% Like the other resources, the URL is built from `repo_url' (with
%% `repo_organization' inserting the `/repos/:org' segment when set), so the
%% caller controls the layout through the config rather than this function
%% requiring a particular field.
%%
%% Examples:
%%
%% ```
%% > Config = (r3_hex_core:default_config())#{
%%       repo_organization => <<"myorg">>, repo_key_lists => KeyLists
%%   },
%% > r3_hex_repo:get_policy(Config, <<"strict-prod">>).
%% {ok, {200, ...,
%%       #{repository => <<"myorg">>,
%%         name => <<"strict-prod">>,
%%         visibility => 'VISIBILITY_PUBLIC'}}}
%% '''
%% @end
get_policy(Config, Name) when is_binary(Name) and is_map(Config) ->
    Verify = maps:get(repo_verify_origin, Config, true),
    Decoder = fun(Data) ->
        case Verify of
            true -> r3_hex_registry:decode_policy(Data, repo_name(Config), Name);
            false -> r3_hex_registry:decode_policy(Data, no_verify, no_verify)
        end
    end,
    get_protobuf(Config, policy, ["policies", Name], Decoder).

%% @doc
%% Gets tarball from the repository.
%%
%% Examples:
%%
%% ```
%% > {ok, {200, _, Tarball}} = r3_hex_repo:get_tarball(r3_hex_core:default_config(), <<"package1">>, <<"1.0.0">>),
%% > {ok, #{metadata := Metadata}} = r3_hex_tarball:unpack(Tarball, "/tmp/package").
%% '''
%% @end
get_tarball(Config, Name, Version) ->
    ReqHeaders = make_headers(Config),

    case get(Config, tarball_url(Config, Name, Version), ReqHeaders) of
        {ok, {200, RespHeaders, Tarball}} ->
            {ok, {200, RespHeaders, Tarball}};
        Other ->
            Other
    end.

%% @doc
%% Gets tarball from the repository and writes it to a file.
%%
%% Examples:
%%
%% ```
%% > {ok, {200, _}} = r3_hex_repo:get_tarball_to_file(r3_hex_core:default_config(), <<"package1">>, <<"1.0.0">>, "/tmp/package.tar"),
%% > {ok, #{metadata := Metadata}} = r3_hex_tarball:unpack({file, "/tmp/package.tar"}, "/tmp/package").
%% '''
%% @end
get_tarball_to_file(Config, Name, Version, Filename) ->
    ReqHeaders = make_headers(Config),

    case get_to_file(Config, tarball_url(Config, Name, Version), ReqHeaders, Filename) of
        {ok, {200, RespHeaders}} ->
            {ok, {200, RespHeaders}};
        Other ->
            Other
    end.

%% @doc
%% Gets docs tarball from the repository.
%%
%% Examples:
%%
%% ```
%% > {ok, {200, _, Docs}} = r3_hex_repo:get_docs(r3_hex_core:default_config(), <<"package1">>, <<"1.0.0">>),
%% > r3_hex_tarball:unpack_docs(Docs, "/tmp/docs")
%% ok
%% '''
get_docs(Config, Name, Version) ->
    ReqHeaders = make_headers(Config),

    case get(Config, docs_url(Config, Name, Version), ReqHeaders) of
        {ok, {200, RespHeaders, Docs}} ->
            {ok, {200, RespHeaders, Docs}};
        Other ->
            Other
    end.

%% @doc
%% Gets docs tarball from the repository and writes it to a file.
%%
%% Examples:
%%
%% ```
%% > {ok, {200, _}} = r3_hex_repo:get_docs_to_file(r3_hex_core:default_config(), <<"package1">>, <<"1.0.0">>, "/tmp/docs.tar.gz"),
%% > ok = r3_hex_tarball:unpack_docs({file, "/tmp/docs.tar.gz"}, "/tmp/docs").
%% '''
get_docs_to_file(Config, Name, Version, Filename) ->
    ReqHeaders = make_headers(Config),

    case get_to_file(Config, docs_url(Config, Name, Version), ReqHeaders, Filename) of
        {ok, {200, RespHeaders}} ->
            {ok, {200, RespHeaders}};
        Other ->
            Other
    end.

%% @doc
%% Gets the public key from the repository.
%%
%% Examples:
%%
%% ```
%% > r3_hex_repo:get_public_key(r3_hex_core:default_config())
%% {ok, {200, _, PublicKey}}
%% '''
get_public_key(Config) ->
    ReqHeaders = make_headers(Config),
    URI = build_url(Config, ["public_key"]),

    case get(Config, URI, ReqHeaders) of
        {ok, {200, RespHeaders, PublicKey}} ->
            {ok, {200, RespHeaders, PublicKey}};
        Other ->
            Other
    end.

%% @doc
%% Gets the key lists from the repository, the files `keys/intermediate' and
%% `keys/signing', and checks them against the `repo_root_keys',
%% `repo_min_key_list_version' and `repo_key_lists' of the config.
%%
%% Returns `{error, key_list_unavailable}' when a file can't be fetched.
%%
%% Returns the key lists to store and to pass as `repo_key_lists' from then
%% on. See {@link r3_hex_registry:update_key_lists/3} for the second map of the
%% result and for the errors.
%%
%% Examples:
%%
%% ```
%% > {ok, KeyLists, _} = r3_hex_repo:update_key_lists(Config),
%% > r3_hex_repo:get_names(Config#{repo_key_lists => KeyLists}).
%% '''
%% @end
update_key_lists(#{repo_root_keys := RootKeys} = Config) when is_list(RootKeys) ->
    case get_key_lists(Config) of
        {ok, Fetched} ->
            Stored =
                case maps:get(repo_key_lists, Config, undefined) of
                    undefined -> none;
                    KeyLists -> KeyLists
                end,
            r3_hex_registry:update_key_lists(Fetched, Stored, key_lists_opts(RootKeys, Config));
        {error, _} = Error ->
            Error
    end.

%% @doc
%% Gets Hex installation versions CSV from repository.
%%
%% Examples:
%%
%% ```
%% > r3_hex_repo:get_hex_installs(r3_hex_core:default_config()).
%% {ok, {200, ..., <<"1.0.0,abc123,1.13.0\n1.1.0,def456,1.14.0\n...">>}}
%% '''
%% @end
get_hex_installs(Config) ->
    ReqHeaders = make_headers(Config),
    URI = build_url(Config, ["installs", "hex-1.x.csv"]),

    case get(Config, URI, ReqHeaders) of
        {ok, {200, RespHeaders, CSV}} ->
            {ok, {200, RespHeaders, CSV}};
        Other ->
            Other
    end.

%% @doc
%% Computes a SHA256 fingerprint of a PEM-encoded public key.
%%
%% Returns a string in the format "SHA256:" followed by base64, which can be used
%% to verify public keys out-of-band.
%%
%% Examples:
%%
%% ```
%% > r3_hex_repo:fingerprint(PublicKeyPem).
%% "SHA256:abc123..."
%% '''
%% @end
-spec fingerprint(binary()) -> string().
fingerprint(PublicKeyPem) when is_binary(PublicKeyPem) ->
    [PemEntry] = public_key:pem_decode(PublicKeyPem),
    PublicKey = public_key:pem_entry_decode(PemEntry),
    application:ensure_all_started(ssh),
    ssh:hostkey_fingerprint(sha256, PublicKey).

%% @doc
%% Compares a PEM-encoded public key against an expected fingerprint.
%%
%% Uses constant-time comparison to prevent timing attacks.
%%
%% Examples:
%%
%% ```
%% > r3_hex_repo:fingerprint_equal(PublicKeyPem, "SHA256:abc123...").
%% true
%% '''
%% @end
-spec fingerprint_equal(binary(), iodata()) -> boolean().
fingerprint_equal(PublicKeyPem, ExpectedFingerprint) when is_binary(PublicKeyPem) ->
    ActualFingerprint = fingerprint(PublicKeyPem),
    constant_time_compare(
        list_to_binary(ActualFingerprint),
        iolist_to_binary(ExpectedFingerprint)
    ).

%% @private
%% Constant-time comparison to prevent timing attacks.
%% Uses crypto:hash_equals/2 on OTP 25+, falls back to manual comparison on older versions.
-if(?OTP_RELEASE >= 25).
constant_time_compare(A, B) when byte_size(A) =/= byte_size(B) ->
    false;
constant_time_compare(A, B) ->
    crypto:hash_equals(A, B).
-else.
constant_time_compare(A, B) when byte_size(A) =:= byte_size(B) ->
    constant_time_compare(A, B, 0);
constant_time_compare(_, _) ->
    false.

constant_time_compare(<<X, RestA/binary>>, <<Y, RestB/binary>>, Acc) ->
    constant_time_compare(RestA, RestB, Acc bor (X bxor Y));
constant_time_compare(<<>>, <<>>, Acc) ->
    Acc =:= 0.
-endif.

%%====================================================================
%% Internal functions
%%====================================================================

%% @private
get(Config, URI, Headers) ->
    r3_hex_http:request(Config, get, URI, Headers, undefined).

%% @private
get_to_file(Config, URI, Headers, Filename) ->
    r3_hex_http:request_to_file(Config, get, URI, Headers, undefined, Filename).

%% @private
get_protobuf(Config, Resource, Segments, Decoder) ->
    ReqHeaders = make_headers(Config),

    case get(Config, build_url(Config, Segments), ReqHeaders) of
        {ok, {200, RespHeaders, Compressed}} ->
            case gunzip(Compressed, Config) of
                {ok, Signed} ->
                    %% The payload hash and the freshness expiry are only ever
                    %% the ones computed here
                    RespHeaders0 = maps:without(
                        [?PAYLOAD_HASH_HEADER, ?FRESHNESS_EXPIRES_HEADER], RespHeaders
                    ),
                    case decode(Signed, Resource, RespHeaders0, Decoder, Config) of
                        {ok, RespHeaders1, Decoded} ->
                            {ok, {200, RespHeaders1, Decoded}};
                        {error, _} = Error ->
                            Error
                    end;
                {error, _} = Error ->
                    Error
            end;
        {ok, {304, RespHeaders, Body}} ->
            RespHeaders0 = maps:without(
                [?PAYLOAD_HASH_HEADER, ?FRESHNESS_EXPIRES_HEADER], RespHeaders
            ),
            case check_not_modified(RespHeaders0, Config) of
                {ok, ExpiresAt} -> {ok, {304, freshness_expires(RespHeaders0, ExpiresAt), Body}};
                {error, _} = Error -> Error
            end;
        Other ->
            Other
    end.

%% @private
%% A resource of a repository with root keys that isn't gzip data gets the
%% error of a resource without a valid signature.
gunzip(Compressed, Config) ->
    MaxSize = registry_max_uncompressed_size(Config),
    case maps:get(repo_root_keys, Config, undefined) of
        undefined ->
            r3_hex_registry:gunzip(Compressed, MaxSize);
        _RootKeys ->
            try
                r3_hex_registry:gunzip(Compressed, MaxSize)
            catch
                error:data_error -> {error, untrusted_signature}
            end
    end.

%% @private
decode(Signed, Resource, RespHeaders, Decoder, Config) ->
    Verify = maps:get(repo_verify, Config, true),

    case {Verify, maps:get(repo_root_keys, Config, undefined)} of
        {true, undefined} ->
            PublicKey = maps:get(repo_public_key, Config),
            case r3_hex_registry:decode_and_verify_signed(Signed, PublicKey) of
                {ok, Payload} ->
                    decoded(Decoder(Payload), RespHeaders);
                Other ->
                    Other
            end;
        {true, RootKeys} ->
            case verify_with_key_lists(Signed, Resource, RespHeaders, RootKeys, Config) of
                {ok, PayloadHash, Payload, ExpiresAt} ->
                    Encoded = hex_encode(PayloadHash),
                    RespHeaders1 = freshness_expires(RespHeaders, ExpiresAt),
                    decoded(Decoder(Payload), RespHeaders1#{?PAYLOAD_HASH_HEADER => Encoded});
                Other ->
                    Other
            end;
        {false, _} ->
            #{payload := Payload} = r3_hex_registry:decode_signed(Signed),
            decoded(Decoder(Payload), RespHeaders)
    end.

%% @private
decoded({ok, Decoded}, RespHeaders) -> {ok, RespHeaders, Decoded};
decoded({error, _} = Error, _RespHeaders) -> Error.

%% @private
%% A repository with root keys is verified with the stored key lists only.
%% Its `repo_public_key' and the RSA signature of the resource aren't read.
verify_with_key_lists(Signed, Resource, RespHeaders, RootKeys, Config) ->
    case signing_keys(RootKeys, Config) of
        {ok, SigningKeys} ->
            case r3_hex_registry:decode_and_verify_signatures(Signed, Resource, SigningKeys) of
                {ok, Payload} ->
                    PayloadHash = crypto:hash(sha256, Payload),
                    case check_freshness(RespHeaders, PayloadHash, SigningKeys) of
                        {ok, ExpiresAt} -> {ok, PayloadHash, Payload, ExpiresAt};
                        {error, _} = Error -> Error
                    end;
                {error, bad_signature} ->
                    {error, untrusted_signature}
            end;
        error ->
            {error, untrusted_signature}
    end.

%% @private
%% A `304' of a repository with root keys is for the cached payload whose
%% hash the caller gives as `repo_payload_hash'.
check_not_modified(RespHeaders, Config) ->
    Verify = maps:get(repo_verify, Config, true),
    case maps:get(repo_root_keys, Config, undefined) of
        RootKeys when Verify, RootKeys =/= undefined ->
            case signing_keys(RootKeys, Config) of
                {ok, SigningKeys} ->
                    PayloadHash = hex_decode(maps:get(repo_payload_hash, Config, undefined)),
                    check_freshness(RespHeaders, PayloadHash, SigningKeys);
                error ->
                    {error, untrusted_freshness}
            end;
        _ ->
            {ok, undefined}
    end.

%% @private
%% The time until which the freshness header of the response is valid goes
%% to the caller in the headers, for the copy of the resource that it stores.
freshness_expires(RespHeaders, undefined) ->
    RespHeaders;
freshness_expires(RespHeaders, ExpiresAt) ->
    RespHeaders#{?FRESHNESS_EXPIRES_HEADER => integer_to_binary(ExpiresAt)}.

%% @private
check_freshness(RespHeaders, PayloadHash, SigningKeys) ->
    Header = maps:get(?FRESHNESS_HEADER, RespHeaders, undefined),
    r3_hex_registry:check_freshness(Header, PayloadHash, SigningKeys, #{}).

%% @private
signing_keys(RootKeys, Config) ->
    case maps:get(repo_key_lists, Config, undefined) of
        #{intermediate := _, signing := _} = KeyLists ->
            case r3_hex_registry:unpack_key_lists(KeyLists, key_lists_opts(RootKeys, Config)) of
                {ok, #{signing_keys := SigningKeys}} -> {ok, SigningKeys};
                {error, _} -> error
            end;
        undefined ->
            error
    end.

%% @private
hex_encode(Binary) ->
    <<<<(hex_digit(N))>> || <<N:4>> <= Binary>>.

%% @private
hex_digit(N) when N < 10 -> $0 + N;
hex_digit(N) -> $a + N - 10.

%% @private
%% `undefined' for anything that isn't the hex encoding of a SHA-256 hash, so
%% that it equals no payload hash
hex_decode(<<Hex:64/binary>>) ->
    try
        <<<<(binary_to_integer(<<Digit>>, 16)):4>> || <<Digit>> <= Hex>>
    catch
        error:badarg -> undefined
    end;
hex_decode(_Other) ->
    undefined.

%% @private
key_lists_opts(RootKeys, Config) ->
    #{
        root_keys => root_keys(RootKeys),
        root_threshold => maps:get(repo_root_threshold, Config),
        min_version => maps:get(repo_min_key_list_version, Config, 0)
    }.

%% @private
root_keys(RootKeys) ->
    [root_key(RootKey) || RootKey <- RootKeys].

%% @private
%% A root key is a P-256 or a P-384 key
root_key(Pem) ->
    case public_key:pem_decode(Pem) of
        [{'SubjectPublicKeyInfo', Der, not_encrypted}] ->
            case r3_hex_registry:public_key_algorithm(Der) of
                {ok, Algorithm} ->
                    #{algorithm => Algorithm, public_key => Der, status => 'KEY_ACTIVE'};
                error ->
                    erlang:error({bad_root_key, Pem})
            end;
        _ ->
            erlang:error({bad_root_key, Pem})
    end.

%% @private
%% Organization repositories use the key lists of their repository, so the
%% files are fetched without `repo_organization' and without `repo_key'.
get_key_lists(Config) ->
    Config1 = Config#{repo_organization => undefined},
    case get_key_list(Config1, "intermediate") of
        {ok, Intermediate} ->
            case get_key_list(Config1, "signing") of
                {ok, Signing} -> {ok, #{intermediate => Intermediate, signing => Signing}};
                {error, _} = Error -> Error
            end;
        {error, _} = Error ->
            Error
    end.

%% @private
get_key_list(Config, Name) ->
    case get(Config, build_url(Config, ["keys", Name]), #{}) of
        {ok, {200, _RespHeaders, Body}} -> {ok, Body};
        _Other -> {error, key_list_unavailable}
    end.

%% @private
%% Configs aren't always built from r3_hex_core:default_config/0, for example
%% rebar3 builds configs for custom repositories from the user's settings
registry_max_uncompressed_size(Config) ->
    Default = maps:get(registry_max_uncompressed_size, r3_hex_core:default_config()),
    maps:get(registry_max_uncompressed_size, Config, Default).

%% @private
verify_repo(Config) ->
    case maps:get(repo_verify_origin, Config, true) of
        true -> repo_name(Config);
        false -> no_verify
    end.

%% @private
repo_name(#{repo_organization := Name}) when is_binary(Name) -> Name;
repo_name(#{repo_name := Name}) when is_binary(Name) -> Name.

%% @private
tarball_url(Config, Name, Version) ->
    Filename = tarball_filename(Name, Version),
    build_url(Config, ["tarballs", Filename]).

%% @private
docs_url(Config, Name, Version) ->
    Filename = docs_filename(Name, Version),
    build_url(Config, ["docs", Filename]).

%% @private
build_url(#{repo_url := URI, repo_organization := Org}, Segments) when is_binary(Org) ->
    Path = r3_hex_api:join_path_segments(["repos", Org | Segments]),
    <<URI/binary, "/", Path/binary>>;
build_url(#{repo_url := URI, repo_organization := undefined}, Segments) ->
    Path = r3_hex_api:join_path_segments(Segments),
    <<URI/binary, "/", Path/binary>>;
build_url(Config, Segments) ->
    build_url(Config#{repo_organization => undefined}, Segments).

%% @private
tarball_filename(Name, Version) ->
    <<Name/binary, "-", Version/binary, ".tar">>.

%% @private
docs_filename(Name, Version) ->
    <<Name/binary, "-", Version/binary, ".tar.gz">>.

%% @private
make_headers(Config) ->
    maps:fold(fun set_header/3, #{}, Config).

%% @private
set_header(http_etag, ETag, Headers) when is_binary(ETag) ->
    maps:put(<<"if-none-match">>, ETag, Headers);
set_header(repo_key, Token, Headers) when is_binary(Token) ->
    maps:put(<<"authorization">>, Token, Headers);
set_header(api_otp, OTP, Headers) when is_binary(OTP) ->
    maps:put(<<"x-hex-otp">>, OTP, Headers);
set_header(_, _, Headers) ->
    Headers.
