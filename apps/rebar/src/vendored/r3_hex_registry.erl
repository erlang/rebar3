%% Vendored from hex_core v0.22.0, do not edit manually

%% @doc
%% Functions for encoding and decoding Hex registries.
-module(r3_hex_registry).
-export([
    encode_names/1,
    decode_names/2,
    build_names/2,
    build_names/3,
    unpack_names/3,
    encode_versions/1,
    decode_versions/2,
    build_versions/2,
    build_versions/3,
    unpack_versions/3,
    encode_package/1,
    decode_package/3,
    build_package/2,
    build_package/3,
    unpack_package/4,
    encode_policy/1,
    decode_policy/3,
    build_policy/2,
    build_policy/3,
    unpack_policy/4,
    encode_signing_keys/1,
    decode_signing_keys/1,
    build_signing_keys/2,
    encode_intermediate_keys/1,
    decode_intermediate_keys/1,
    build_intermediate_keys/2,
    trusted_root_keys/2,
    update_key_lists/3,
    unpack_key_lists/2,
    build_freshness/3,
    check_freshness/4,
    sign_protobuf/2,
    sign_protobuf/4,
    sign_keys/3,
    decode_and_verify_signatures/3,
    public_key_der/1,
    public_key_algorithm/1,
    gunzip/2,
    decode_signed/1,
    decode_and_verify_signed/2,
    sign/2,
    verify/3
]).
-include_lib("public_key/include/public_key.hrl").

-type private_key() :: #'RSAPrivateKey'{} | binary().
-type public_key() :: #'RSAPublicKey'{} | binary().
-type signing_key() ::
    #'ECPrivateKey'{}
    | #{public_key := binary(), sign := fun((binary()) -> binary())}.
-type key() :: #{
    algorithm =>
        'KEY_ALGORITHM_UNSPECIFIED'
        | 'KEY_ALGORITHM_ECDSA_P256_SHA256'
        | 'KEY_ALGORITHM_ECDSA_P384_SHA384'
        | integer(),
    public_key := binary(),
    status => 'KEY_STATUS_UNSPECIFIED' | 'KEY_ACTIVE' | 'KEY_RETIRING' | 'KEY_REVOKED' | integer(),
    retires_at => integer()
}.
-type resource() :: names | versions | package | policy.
-type key_list() :: intermediate_keys | signing_keys.
-type key_lists() :: #{intermediate := binary(), signing := binary()}.
-type key_lists_opts() :: #{
    root_keys := [key()],
    root_threshold => pos_integer(),
    min_version => non_neg_integer(),
    now => integer()
}.
-type key_list_error() ::
    untrusted_key_list
    | key_list_rollback
    | key_list_conflict
    | {key_list_expired, ExpiresAt :: integer()}
    | {key_list_expiry_too_far, ExpiresAt :: integer()}.

%% A signing key list can expire at most this many seconds from now
-define(SIGNING_KEYS_MAX_VALIDITY, 60 * 24 * 60 * 60).
%% An intermediate key list can expire at most this many seconds from now
-define(INTERMEDIATE_KEYS_MAX_VALIDITY, 400 * 24 * 60 * 60).
%% A freshness key is named by a signing key list, so a freshness entry isn't
%% valid for longer than such a list
-define(FRESHNESS_MAX_VALIDITY, ?SIGNING_KEYS_MAX_VALIDITY).
-define(MAX_SIGNATURES, 16).
%% The payload of a key list is decoded before its signatures are verified,
%% because the list names the root keys that it revokes
-define(KEY_LIST_MAX_UNCOMPRESSED_SIZE, 64 * 1024).
%% A DER-encoded SubjectPublicKeyInfo of a P-256 or P-384 key up to the
%% coordinates of the uncompressed point
-define(P256_PUBLIC_KEY,
    <<16#30, 16#59, 16#30, 16#13, 6, 7, 16#2A, 16#86, 16#48, 16#CE, 16#3D, 2, 1, 6, 8, 16#2A, 16#86,
        16#48, 16#CE, 16#3D, 3, 1, 7, 3, 16#42, 0, 4>>
).
-define(P384_PUBLIC_KEY,
    <<16#30, 16#76, 16#30, 16#10, 6, 7, 16#2A, 16#86, 16#48, 16#CE, 16#3D, 2, 1, 6, 5, 16#2B, 16#81,
        4, 0, 16#22, 3, 16#62, 0, 4>>
).

%%====================================================================
%% API functions
%%====================================================================

%% @doc
%% Builds names resource.
build_names(Names, PrivateKey) ->
    Payload = encode_names(Names),
    zlib:gzip(sign_protobuf(Payload, PrivateKey)).

%% @doc
%% Builds names resource and signs it with the given signing keys.
%%
%% The RSA signature is added only when `PrivateKey' isn't `none'.
%%
%% Raises `{bad_signature, KeyId}' when a key returns a signature that doesn't
%% verify with its public key. `KeyId' is the SHA-256 hash of that public key.
-spec build_names(map(), private_key() | none, [signing_key()]) -> binary().
build_names(Names, PrivateKey, SigningKeys) ->
    Payload = encode_names(Names),
    zlib:gzip(sign_protobuf(names, Payload, PrivateKey, SigningKeys)).

%% @doc
%% Unpacks names resource.
unpack_names(Payload, Repository, PublicKey) ->
    case gunzip_and_verify(Payload, PublicKey) of
        {ok, Names} -> decode_names(Names, Repository);
        Other -> Other
    end.

%% @private
encode_names(Names) ->
    r3_hex_pb_names:encode_msg(Names, 'Names').

%% @private
decode_names(Payload, no_verify) ->
    {ok, r3_hex_pb_names:decode_msg(Payload, 'Names')};
decode_names(Payload, Repository) ->
    case r3_hex_pb_names:decode_msg(Payload, 'Names') of
        #{repository := Repository, packages := _Packages} = Result ->
            {ok, Result};
        _ ->
            {error, bad_repo_name}
    end.

%% @doc
%% Builds versions resource.
build_versions(Versions, PrivateKey) ->
    Payload = encode_versions(Versions),
    zlib:gzip(sign_protobuf(Payload, PrivateKey)).

%% @doc
%% Builds versions resource and signs it with the given signing keys.
%%
%% The RSA signature is added only when `PrivateKey' isn't `none'.
%%
%% Raises `{bad_signature, KeyId}' when a key returns a signature that doesn't
%% verify with its public key. `KeyId' is the SHA-256 hash of that public key.
-spec build_versions(map(), private_key() | none, [signing_key()]) -> binary().
build_versions(Versions, PrivateKey, SigningKeys) ->
    Payload = encode_versions(Versions),
    zlib:gzip(sign_protobuf(versions, Payload, PrivateKey, SigningKeys)).

%% @doc
%% Unpacks versions resource.
unpack_versions(Payload, Repository, PublicKey) ->
    case gunzip_and_verify(Payload, PublicKey) of
        {ok, Versions} -> decode_versions(Versions, Repository);
        Other -> Other
    end.

%% @private
encode_versions(Versions) ->
    r3_hex_pb_versions:encode_msg(Versions, 'Versions').

%% @private
decode_versions(Payload, no_verify) ->
    {ok, r3_hex_pb_versions:decode_msg(Payload, 'Versions')};
decode_versions(Payload, Repository) ->
    case r3_hex_pb_versions:decode_msg(Payload, 'Versions') of
        #{repository := Repository, packages := _Packages} = Result ->
            {ok, Result};
        _ ->
            {error, bad_repo_name}
    end.

%% @doc
%% Builds package resource.
build_package(Package, PrivateKey) ->
    Payload = encode_package(Package),
    zlib:gzip(sign_protobuf(Payload, PrivateKey)).

%% @doc
%% Builds package resource and signs it with the given signing keys.
%%
%% The RSA signature is added only when `PrivateKey' isn't `none'.
%%
%% Raises `{bad_signature, KeyId}' when a key returns a signature that doesn't
%% verify with its public key. `KeyId' is the SHA-256 hash of that public key.
-spec build_package(map(), private_key() | none, [signing_key()]) -> binary().
build_package(Package, PrivateKey, SigningKeys) ->
    Payload = encode_package(Package),
    zlib:gzip(sign_protobuf(package, Payload, PrivateKey, SigningKeys)).

%% @doc
%% Unpacks package resource.
unpack_package(Payload, Repository, Name, PublicKey) ->
    case gunzip_and_verify(Payload, PublicKey) of
        {ok, Package} -> decode_package(Package, Repository, Name);
        Other -> Other
    end.

%% @private
encode_package(Package) ->
    r3_hex_pb_package:encode_msg(Package, 'Package').

%% @private
decode_package(Payload, no_verify, no_verify) ->
    {ok, r3_hex_pb_package:decode_msg(Payload, 'Package')};
decode_package(Payload, Repository, Package) ->
    case r3_hex_pb_package:decode_msg(Payload, 'Package') of
        #{repository := Repository, name := Package, releases := _Releases} = Result ->
            {ok, Result};
        _ ->
            {error, bad_repo_name}
    end.

%% @doc
%% Builds policy resource.
build_policy(Policy, PrivateKey) ->
    Payload = encode_policy(Policy),
    zlib:gzip(sign_protobuf(Payload, PrivateKey)).

%% @doc
%% Builds policy resource and signs it with the given signing keys.
%%
%% The RSA signature is added only when `PrivateKey' isn't `none'.
%%
%% Raises `{bad_signature, KeyId}' when a key returns a signature that doesn't
%% verify with its public key. `KeyId' is the SHA-256 hash of that public key.
-spec build_policy(map(), private_key() | none, [signing_key()]) -> binary().
build_policy(Policy, PrivateKey, SigningKeys) ->
    Payload = encode_policy(Policy),
    zlib:gzip(sign_protobuf(policy, Payload, PrivateKey, SigningKeys)).

%% @doc
%% Unpacks policy resource.
unpack_policy(Payload, Repository, Name, PublicKey) ->
    case gunzip_and_verify(Payload, PublicKey) of
        {ok, Policy} -> decode_policy(Policy, Repository, Name);
        Other -> Other
    end.

%% @private
encode_policy(Policy) ->
    r3_hex_pb_policy:encode_msg(Policy, 'Policy').

%% @private
decode_policy(Payload, no_verify, no_verify) ->
    {ok, r3_hex_pb_policy:decode_msg(Payload, 'Policy')};
decode_policy(Payload, Repository, Name) ->
    case r3_hex_pb_policy:decode_msg(Payload, 'Policy') of
        #{repository := Repository, name := Name} = Result ->
            {ok, Result};
        _ ->
            {error, bad_repo_name}
    end.

%% @doc
%% Builds signing key list, signed by the given intermediate keys.
%%
%% Raises `{bad_signature, KeyId}' when a key returns a signature that doesn't
%% verify with its public key. `KeyId' is the SHA-256 hash of that public key.
-spec build_signing_keys(map(), [signing_key()]) -> binary().
build_signing_keys(SigningKeys, IntermediateKeys) ->
    Payload = encode_signing_keys(SigningKeys),
    zlib:gzip(sign_keys(signing_keys, Payload, IntermediateKeys)).

%% @private
encode_signing_keys(SigningKeys) ->
    r3_hex_pb_signed:encode_msg(SigningKeys, 'SigningKeys').

%% @private
decode_signing_keys(Payload) ->
    r3_hex_pb_signed:decode_msg(Payload, 'SigningKeys').

%% @doc
%% Builds intermediate key list, signed by the given root keys.
%%
%% Raises `{bad_signature, KeyId}' when a key returns a signature that doesn't
%% verify with its public key. `KeyId' is the SHA-256 hash of that public key.
-spec build_intermediate_keys(map(), [signing_key()]) -> binary().
build_intermediate_keys(IntermediateKeys, RootKeys) ->
    Payload = encode_intermediate_keys(IntermediateKeys),
    zlib:gzip(sign_keys(intermediate_keys, Payload, RootKeys)).

%% @doc
%% Returns the configured root keys that the stored intermediate key list
%% doesn't revoke.
%%
%% The `status' of a configured root key isn't used. A configured root key
%% isn't trusted if `root_keys' of the stored list has an entry with the same
%% `public_key' and a status other than `KEY_ACTIVE' or `KEY_RETIRING'. That
%% includes an absent status and a status that the client doesn't know. A
%% configured root key without an entry in `root_keys' is trusted.
%%
%% With `none', all configured root keys are trusted.
-spec trusted_root_keys([key()], map() | none) -> [key()].
trusted_root_keys(ConfiguredRootKeys, none) ->
    ConfiguredRootKeys;
trusted_root_keys(ConfiguredRootKeys, #{root_keys := StoredRootKeys}) ->
    Revoked = [
        PublicKey
     || #{public_key := PublicKey} = Key <- StoredRootKeys, not usable_root_key(Key)
    ],
    [
        Key
     || #{public_key := PublicKey} = Key <- ConfiguredRootKeys, not lists:member(PublicKey, Revoked)
    ].

%% @doc
%% Checks the key lists that a client fetched against the ones it stored, and
%% returns the lists to store.
%%
%% `Fetched' and `Stored' hold the files `keys/intermediate' and
%% `keys/signing' as the repository serves them. `Stored' is `none' for a
%% client without stored lists. Stored lists whose intermediate key list
%% can't be decoded count as `none', and a stored signing key list that can't
%% be decoded isn't used. The versions of stored lists whose intermediate key
%% list has a version below `min_version' aren't compared.
%%
%% Options:
%%
%%   * `root_keys' - the root keys the client is configured with
%%   * `root_threshold' - how many different trusted root keys have to sign
%%     the intermediate key list, at least 1 (default: `1')
%%   * `min_version' - the lowest version of the intermediate key list that
%%     the client accepts (default: `0')
%%   * `now' - Unix time in seconds (default: the system time)
%%
%% The second map of the result has:
%%
%%   * `revoked' - `true' when a key that is usable in the stored lists
%%     isn't usable in the fetched ones, also when the stored lists are
%%     below `min_version'. The client then drops the registry files it
%%     cached.
%%   * `root_keys_retiring' - `true' when the fetched intermediate key list
%%     marks no configured root key `KEY_ACTIVE'. The client then tells the
%%     user to update it.
%%   * `retires_at' - the latest `retires_at' of the configured root keys
%%     that the list marks `KEY_RETIRING', or `undefined'
%%
%% Errors:
%%
%%   * `untrusted_key_list' - a list isn't signed by the keys trusted for
%%     it, or by too few root keys, or can't be decoded, or the intermediate
%%     key list doesn't keep a configured root key revoked that the stored
%%     list revokes, or has a root key of an ECDSA algorithm in another
%%     encoding than DER with a named curve and the uncompressed point
%%   * `key_list_rollback' - a list has a lower version than the stored one,
%%     than `min_version', or, for the signing key list, than the
%%     `min_signing_keys_version' of the intermediate key list
%%   * `key_list_conflict' - a list has the version of the stored one and
%%     different contents
%%   * `{key_list_expired, ExpiresAt}' - a list is expired
%%   * `{key_list_expiry_too_far, ExpiresAt}' - the signing key list expires
%%     more than 60 days from now, or the intermediate key list more than 400
%%     days from now
-spec update_key_lists(key_lists(), key_lists() | none, key_lists_opts()) ->
    {ok, key_lists(), #{
        revoked := boolean(),
        root_keys_retiring := boolean(),
        retires_at := integer() | undefined
    }}
    | {error, key_list_error()}.
update_key_lists(
    #{intermediate := _, signing := _} = Fetched, Stored0, #{root_keys := RootKeys} = Opts
) ->
    MinVersion = maps:get(min_version, Opts, 0),
    Now = maps:get(now, Opts, erlang:system_time(second)),
    Decoded = stored_key_lists(Stored0),
    Stored =
        case Decoded of
            #{intermediate := #{list := #{version := Version}}} when Version < MinVersion -> none;
            _ -> Decoded
        end,
    try
        Threshold = root_threshold(Opts),
        Intermediate = newest_intermediate_keys(
            Fetched, Stored, stored_root_keys(Decoded), RootKeys, Threshold, MinVersion, Now
        ),
        Signing = newest_signing_keys(Fetched, Stored, Intermediate, Now),
        Info = maps:merge(
            #{revoked => revoked(Decoded, Intermediate, Signing)},
            root_keys_retiring(RootKeys, Intermediate)
        ),
        {ok, maps:with([intermediate, signing], Fetched), Info}
    catch
        throw:{key_list_error, Reason} -> {error, Reason}
    end.

%% @doc
%% Verifies stored key lists from the configured root keys down, and returns
%% both lists decoded.
%%
%% `KeyLists' holds the files `keys/intermediate' and `keys/signing' as
%% {@link update_key_lists/3} returned them. Takes the options of that
%% function. An intermediate key list with a version below `min_version'
%% returns `{error, key_list_rollback}'.
-spec unpack_key_lists(key_lists(), key_lists_opts()) ->
    {ok, #{intermediate_keys := map(), signing_keys := map()}}
    | {error, untrusted_key_list | key_list_rollback | {key_list_expired, integer()}}.
unpack_key_lists(#{intermediate := _, signing := _} = KeyLists, #{root_keys := RootKeys} = Opts) ->
    Now = maps:get(now, Opts, erlang:system_time(second)),
    try
        Intermediate = decode_key_list(intermediate, KeyLists),
        #{list := #{version := Version} = IntermediateList} = Intermediate,
        Version < maps:get(min_version, Opts, 0) andalso
            throw({key_list_error, key_list_rollback}),
        verify_key_list(
            intermediate_keys,
            Intermediate,
            trusted_root_keys(RootKeys, IntermediateList),
            root_threshold(Opts),
            Now
        ),
        Signing = decode_key_list(signing, KeyLists),
        #{list := SigningList} = Signing,
        check_min_signing_keys_version(SigningList, IntermediateList),
        IntermediateKeys = usable_keys(maps:get(intermediate_keys, IntermediateList, [])),
        verify_key_list(signing_keys, Signing, IntermediateKeys, 1, Now),
        {ok, #{intermediate_keys => IntermediateList, signing_keys => SigningList}}
    catch
        throw:{key_list_error, Reason} -> {error, Reason}
    end.

%% @doc
%% Builds the value of the `x-hex-freshness' response header for a payload
%% hash, with one entry for each of the given freshness keys.
%%
%% `PayloadHash' is the SHA-256 of the `payload' of the `Signed' message in
%% the response. An entry is `expires=EXPIRES; key=KEY; sig=SIGNATURE': the
%% expiry in Unix seconds, the SHA-256 of the key's DER-encoded
%% SubjectPublicKeyInfo in lowercase hex, and the signature in base64. The
%% entries are separated by commas.
-spec build_freshness(binary(), non_neg_integer(), [signing_key()]) -> binary().
build_freshness(PayloadHash, ExpiresAt, FreshnessKeys) ->
    Signatures = signatures(
        prefix(freshness), freshness_payload(ExpiresAt, PayloadHash), FreshnessKeys
    ),
    Entries = [
        [
            <<"expires=">>,
            integer_to_binary(ExpiresAt),
            <<"; key=">>,
            hex_encode(KeyId),
            <<"; sig=">>,
            base64:encode(Signature)
        ]
     || #{key_id := KeyId, signature := Signature} <- Signatures
    ],
    iolist_to_binary(lists:join(<<", ">>, Entries)).

%% @doc
%% Checks the `x-hex-freshness' header of a response against the freshness
%% keys of the decoded signing key list.
%%
%% `Header' is the header value, or `undefined' for a response without the
%% header. `PayloadHash' is the SHA-256 of the `payload' of the `Signed'
%% message that the response is for. A signing key list without freshness
%% keys turns the check off, and the result is `{ok, undefined}'.
%%
%% Returns the latest `expires' of the entries that count. A caller that
%% stores the response uses the stored copy after a failed fetch only until
%% then.
%%
%% An entry of the header counts when a usable freshness key signed it for
%% the payload hash and it expires at most 60 days from now. Entries that
%% can't be parsed are skipped.
%%
%% Options:
%%
%%   * `now' - Unix time in seconds (default: the system time)
%%
%% Errors:
%%
%%   * `untrusted_freshness' - the header is missing or has no entry that
%%     counts
%%   * `{freshness_expired, ExpiresAt}' - every entry that counts is expired.
%%     `ExpiresAt' is the latest expiry among them.
-spec check_freshness(binary() | undefined, binary(), map(), #{now => integer()}) ->
    {ok, integer() | undefined}
    | {error, untrusted_freshness | {freshness_expired, integer()}}.
check_freshness(Header, PayloadHash, SigningKeys, Opts) ->
    case maps:get(freshness_keys, SigningKeys, []) of
        [] ->
            {ok, undefined};
        FreshnessKeys ->
            Now = maps:get(now, Opts, erlang:system_time(second)),
            Keys = usable_keys(FreshnessKeys),
            Valid = [
                ExpiresAt
             || #{expires := ExpiresAt} = Entry <- freshness_entries(Header),
                ExpiresAt =< Now + ?FRESHNESS_MAX_VALIDITY,
                valid_freshness_entry(Entry, PayloadHash, Keys)
            ],
            case Valid of
                [] ->
                    {error, untrusted_freshness};
                _ ->
                    case lists:max(Valid) of
                        ExpiresAt when ExpiresAt =< Now -> {error, {freshness_expired, ExpiresAt}};
                        ExpiresAt -> {ok, ExpiresAt}
                    end
            end
    end.

%% @private
encode_intermediate_keys(IntermediateKeys) ->
    r3_hex_pb_signed:encode_msg(IntermediateKeys, 'IntermediateKeys').

%% @private
decode_intermediate_keys(Payload) ->
    r3_hex_pb_signed:decode_msg(Payload, 'IntermediateKeys').

%% @private
sign_protobuf(Payload, PrivateKey) ->
    Signature = sign(Payload, PrivateKey),
    r3_hex_pb_signed:encode_msg(#{payload => Payload, signature => Signature}, 'Signed').

%% @private
%% Raises `{bad_signature, KeyId}' when a key returns a signature that doesn't
%% verify with its public key. `KeyId' is the SHA-256 hash of that public key.
-spec sign_protobuf(resource(), binary(), private_key() | none, [signing_key()]) -> binary().
sign_protobuf(Resource, Payload, PrivateKey, SigningKeys) ->
    Signatures = signatures(prefix(Resource), Payload, SigningKeys),
    Signed = #{payload => Payload, signatures => Signatures},
    r3_hex_pb_signed:encode_msg(rsa_sign_protobuf(Signed, PrivateKey), 'Signed').

%% @private
%% Raises `{bad_signature, KeyId}' when a key returns a signature that doesn't
%% verify with its public key. `KeyId' is the SHA-256 hash of that public key.
-spec sign_keys(key_list(), binary(), [signing_key()]) -> binary().
sign_keys(KeyList, Payload, Keys) ->
    Signatures = signatures(prefix(KeyList), Payload, Keys),
    r3_hex_pb_signed:encode_msg(#{payload => Payload, signatures => Signatures}, 'SignedKeys').

%% @private
%% Decompresses a gzipped registry resource, stopping as soon as the output
%% exceeds `MaxSize' bytes. Registry resources are decompressed before their
%% signature is verified, so the limit applies to unauthenticated data.
-spec gunzip(binary(), pos_integer() | infinity) ->
    {ok, binary()} | {error, {too_big_uncompressed, pos_integer()}}.
gunzip(Compressed, MaxSize) ->
    Z = zlib:open(),
    try
        ok = zlib:inflateInit(Z, 31, reset),
        gunzip_loop(Z, zlib:safeInflate(Z, Compressed), MaxSize, <<>>)
    after
        zlib:close(Z)
    end.

%% @private
decode_signed(Signed) ->
    r3_hex_pb_signed:decode_msg(Signed, 'Signed').

%% @private
-spec decode_and_verify_signed(binary(), public_key()) -> {ok, binary()} | {error, term()}.
decode_and_verify_signed(Signed, PublicKey) ->
    try
        check_signature_entries(Signed, 3),
        decode_signed(Signed)
    of
        #{payload := Payload, signature := Signature} when is_binary(Payload) ->
            case verify(Payload, Signature, PublicKey) of
                true -> {ok, Payload};
                false -> {error, bad_signature};
                {error, Reason} -> {error, Reason}
            end;
        _ ->
            {error, bad_signature}
    catch
        error:{gpb_error, _} -> {error, bad_signature}
    end.

%% @doc
%% Verifies that a registry resource is signed by a usable key of the given
%% signing key list, with the prefix of `Resource'.
-spec decode_and_verify_signatures(binary(), resource(), map()) ->
    {ok, binary()} | {error, bad_signature}.
decode_and_verify_signatures(Signed, Resource, #{signing_keys := SigningKeys}) ->
    decode_and_verify('Signed', Signed, prefix(Resource), usable_keys(SigningKeys)).

%% @doc
%% Returns the DER-encoded SubjectPublicKeyInfo of a signing key.
-spec public_key_der(signing_key()) -> binary().
public_key_der(#{public_key := PublicKey}) ->
    PublicKey;
public_key_der(#'ECPrivateKey'{parameters = {namedCurve, Curve} = Parameters} = Key) when
    Curve =:= ?'secp256r1'; Curve =:= ?'secp384r1'
->
    Point = #'ECPoint'{point = Key#'ECPrivateKey'.publicKey},
    {'SubjectPublicKeyInfo', Der, not_encrypted} =
        public_key:pem_entry_encode('SubjectPublicKeyInfo', {Point, Parameters}),
    Der.

%% @doc
%% Returns the algorithm of a DER-encoded SubjectPublicKeyInfo:
%% `KEY_ALGORITHM_ECDSA_P256_SHA256' for a P-256 key and
%% `KEY_ALGORITHM_ECDSA_P384_SHA384' for a P-384 key.
-spec public_key_algorithm(binary()) ->
    {ok, 'KEY_ALGORITHM_ECDSA_P256_SHA256' | 'KEY_ALGORITHM_ECDSA_P384_SHA384'} | error.
public_key_algorithm(PublicKey) ->
    case ec_public_key(PublicKey) of
        {ok, Algorithm, _Key} -> {ok, Algorithm};
        error -> error
    end.

%% @private
%% Keys are compared by their `public_key' bytes, so a key is accepted in one
%% encoding only: DER with a named curve and the uncompressed point, which is
%% a fixed prefix followed by the two coordinates.
ec_public_key(<<Prefix:27/binary, _:64/binary>> = PublicKey) when Prefix =:= ?P256_PUBLIC_KEY ->
    decode_ec_public_key(PublicKey, 'KEY_ALGORITHM_ECDSA_P256_SHA256');
ec_public_key(<<Prefix:24/binary, _:96/binary>> = PublicKey) when Prefix =:= ?P384_PUBLIC_KEY ->
    decode_ec_public_key(PublicKey, 'KEY_ALGORITHM_ECDSA_P384_SHA384');
ec_public_key(_PublicKey) ->
    error.

%% @private
decode_ec_public_key(PublicKey, Algorithm) ->
    try public_key:pem_entry_decode({'SubjectPublicKeyInfo', PublicKey, not_encrypted}) of
        {#'ECPoint'{}, {namedCurve, _}} = Key -> {ok, Algorithm, Key};
        _ -> error
    catch
        error:_ -> error
    end.

%% @private
-spec sign(binary(), private_key()) -> binary().
sign(Binary, PrivateKey) ->
    {ok, RSAPrivateKey} = key(PrivateKey),
    public_key:sign(Binary, sha512, RSAPrivateKey).

%% @private
-spec verify(binary(), binary(), public_key()) -> boolean() | {error, term()}.
verify(Binary, Signature, PublicKey) ->
    case key(PublicKey) of
        {ok, RSAPublicKey} -> public_key:verify(Binary, sha512, Signature, RSAPublicKey);
        {error, Reason} -> {error, Reason}
    end.

%%====================================================================
%% Internal functions
%%====================================================================

%% @private
gunzip_and_verify(Payload, PublicKey) ->
    MaxSize = maps:get(registry_max_uncompressed_size, r3_hex_core:default_config()),
    case gunzip(Payload, MaxSize) of
        {ok, Signed} -> decode_and_verify_signed(Signed, PublicKey);
        {error, _} = Error -> Error
    end.

%% @private
%% Each output is appended to one binary, which the runtime grows in place,
%% so memory use follows the output size however many gzip members the input
%% has, and the binary is returned without another copy
gunzip_loop(Z, {Status, Output}, MaxSize, Acc0) ->
    Acc = gunzip_append(Output, Acc0),
    case is_integer(MaxSize) andalso byte_size(Acc) > MaxSize of
        true ->
            {error, {too_big_uncompressed, MaxSize}};
        false when Status =:= continue ->
            gunzip_loop(Z, zlib:safeInflate(Z, []), MaxSize, Acc);
        false when Status =:= finished ->
            %% Raises data_error when the input ends before the gzip stream does
            zlib:inflateEnd(Z),
            {ok, Acc}
    end.

%% @private
gunzip_append([], Acc) ->
    Acc;
gunzip_append([Output | Rest], Acc) ->
    gunzip_append(Rest, gunzip_append(Output, Acc));
gunzip_append(Output, Acc) when is_binary(Output) ->
    <<Acc/binary, Output/binary>>.

%% @private
%% Anyone who passes a response on can add entries, and each one costs a
%% verification
freshness_entries(Header) when is_binary(Header) ->
    case length(binary:split(Header, <<",">>, [global])) > ?MAX_SIGNATURES of
        true -> [];
        false -> parse_freshness(Header)
    end;
freshness_entries(Header) ->
    parse_freshness(Header).

%% @private
parse_freshness(Header) when is_binary(Header) ->
    lists:filtermap(fun parse_freshness_entry/1, binary:split(Header, <<",">>, [global]));
parse_freshness(_Header) ->
    [].

%% @private
%% An entry has each of expires, key and sig once. The expiry is signed as 8
%% bytes, so a number that doesn't fit isn't one that the signature covers.
parse_freshness_entry(Entry) ->
    try
        Parameters = [
            freshness_parameter(Part)
         || Part <- binary:split(Entry, <<";">>, [global])
        ],
        [Expires] = [Value || {<<"expires">>, Value} <- Parameters],
        [Key] = [Value || {<<"key">>, Value} <- Parameters],
        [Sig] = [Value || {<<"sig">>, Value} <- Parameters],
        true =
            Expires =/= <<>> andalso
                lists:all(
                    fun(Digit) -> Digit >= $0 andalso Digit =< $9 end, binary_to_list(Expires)
                ),
        ExpiresAt = binary_to_integer(Expires),
        true = ExpiresAt < (1 bsl 63),
        Signature = base64:decode(Sig),
        true = base64:encode(Signature) =:= Sig,
        {true, #{expires => ExpiresAt, key_id => hex_decode(Key), signature => Signature}}
    catch
        error:_ -> false
    end.

%% @private
freshness_parameter(Part) ->
    case binary:split(Part, <<"=">>) of
        [Name, Value] -> {trim(Name), trim(Value)};
        [Name] -> {trim(Name), <<>>}
    end.

%% @private
%% Spaces and tabs are the whitespace of an HTTP field value
trim(<<Char, Rest/binary>>) when Char =:= $\s; Char =:= $\t ->
    trim(Rest);
trim(Binary) ->
    case Binary of
        <<>> ->
            <<>>;
        _ ->
            case binary:last(Binary) of
                Char when Char =:= $\s; Char =:= $\t ->
                    trim(binary:part(Binary, 0, byte_size(Binary) - 1));
                _ ->
                    Binary
            end
    end.

%% @private
valid_freshness_entry(#{expires := ExpiresAt} = Entry, PayloadHash, Keys) when
    is_binary(PayloadHash)
->
    Prefix = prefix(freshness),
    Message = <<Prefix/binary, (freshness_payload(ExpiresAt, PayloadHash))/binary>>,
    signed_by(Message, [maps:with([key_id, signature], Entry)], Keys);
valid_freshness_entry(_Entry, _PayloadHash, _Keys) ->
    false.

%% @private
hex_encode(Binary) ->
    <<<<(hex_digit(N))>> || <<N:4>> <= Binary>>.

%% @private
hex_digit(N) when N < 10 -> $0 + N;
hex_digit(N) -> $a + N - 10.

%% @private
hex_decode(Hex) when byte_size(Hex) rem 2 =:= 0 ->
    <<<<(hex_value(Digit)):4>> || <<Digit>> <= Hex>>.

%% @private
hex_value(Digit) when Digit >= $0, Digit =< $9 -> Digit - $0;
hex_value(Digit) when Digit >= $a, Digit =< $f -> Digit - $a + 10.

%% @private
freshness_payload(ExpiresAt, PayloadHash) ->
    <<ExpiresAt:64/signed-big, PayloadHash/binary>>.

%% @private
stored_key_lists(none) ->
    none;
stored_key_lists(#{intermediate := _, signing := _} = Stored) ->
    try decode_key_list(intermediate, Stored) of
        Intermediate ->
            Signing =
                try
                    decode_key_list(signing, Stored)
                catch
                    throw:{key_list_error, _} -> none
                end,
            #{intermediate => Intermediate, signing => Signing}
    catch
        throw:{key_list_error, _} -> none
    end.

%% @private
%% The list has to verify with the root keys that the stored list trusts and
%% with the ones that it trusts itself, which is what unpack_key_lists/2
%% checks once the list is stored.
%%
%% `StoredRootKeys' is the stored intermediate key list also when it is below
%% `MinVersion', so the root keys that it revokes stay revoked. `Stored' is
%% `none' then, and only the versions aren't compared.
newest_intermediate_keys(Fetched, Stored, StoredRootKeys, RootKeys, Threshold, MinVersion, Now) ->
    #{payload := Payload, list := #{version := Version, expires_at := ExpiresAt} = List} =
        Intermediate = decode_key_list(intermediate, Fetched),
    Trusted = trusted_root_keys(trusted_root_keys(RootKeys, StoredRootKeys), List),
    signers(intermediate_keys, Intermediate, Trusted) >= Threshold orelse
        throw({key_list_error, untrusted_key_list}),
    case Stored of
        none ->
            Version < MinVersion andalso throw({key_list_error, key_list_rollback});
        #{intermediate := #{payload := StoredPayload, list := #{version := StoredVersion}}} ->
            Version < StoredVersion andalso throw({key_list_error, key_list_rollback}),
            Version =:= StoredVersion andalso Payload =/= StoredPayload andalso
                throw({key_list_error, key_list_conflict})
    end,
    keeps_revoked_root_keys(RootKeys, StoredRootKeys, List) orelse
        throw({key_list_error, untrusted_key_list}),
    ExpiresAt =< Now andalso throw({key_list_error, {key_list_expired, ExpiresAt}}),
    ExpiresAt > Now + ?INTERMEDIATE_KEYS_MAX_VALIDITY andalso
        throw({key_list_error, {key_list_expiry_too_far, ExpiresAt}}),
    List.

%% @private
stored_root_keys(none) -> none;
stored_root_keys(#{intermediate := #{list := List}}) -> List.

%% @private
%% A configured root key that the stored list revokes stays revoked. A
%% fetched list that leaves the key out, or lists it as usable, would make a
%% client trust it again.
keeps_revoked_root_keys(_RootKeys, none, _List) ->
    true;
keeps_revoked_root_keys(RootKeys, StoredList, List) ->
    Configured = [PublicKey || #{public_key := PublicKey} <- RootKeys],
    Revoked = fun(Keys) ->
        [
            PublicKey
         || #{public_key := PublicKey} = Key <- Keys,
            not usable_root_key(Key),
            lists:member(PublicKey, Configured)
        ]
    end,
    Revoked(maps:get(root_keys, StoredList, [])) -- Revoked(maps:get(root_keys, List, [])) =:= [].

%% @private
%% A stored signing key list only counts for the rollback check when a
%% usable intermediate key of the fetched intermediate key list signed it.
newest_signing_keys(Fetched, Stored, IntermediateList, Now) ->
    #{payload := Payload, list := #{version := Version, expires_at := ExpiresAt} = List} =
        Signing = decode_key_list(signing, Fetched),
    Keys = usable_keys(maps:get(intermediate_keys, IntermediateList, [])),
    signed_key_list(signing_keys, Signing, Keys) orelse
        throw({key_list_error, untrusted_key_list}),
    check_min_signing_keys_version(List, IntermediateList),
    case Stored of
        #{
            signing := #{payload := StoredPayload, list := #{version := StoredVersion}} =
                StoredSigning
        } ->
            case signed_key_list(signing_keys, StoredSigning, Keys) of
                true ->
                    Version < StoredVersion andalso throw({key_list_error, key_list_rollback}),
                    Version =:= StoredVersion andalso Payload =/= StoredPayload andalso
                        throw({key_list_error, key_list_conflict});
                false ->
                    ok
            end;
        _ ->
            ok
    end,
    ExpiresAt =< Now andalso throw({key_list_error, {key_list_expired, ExpiresAt}}),
    ExpiresAt > Now + ?SIGNING_KEYS_MAX_VALIDITY andalso
        throw({key_list_error, {key_list_expiry_too_far, ExpiresAt}}),
    List.

%% @private
%% The lowest version of the signing key list that the intermediate key list
%% allows. It doesn't depend on a stored list, so it also holds after the
%% intermediate key that signed the stored list is revoked.
check_min_signing_keys_version(#{version := Version}, IntermediateList) ->
    case maps:get(min_signing_keys_version, IntermediateList, 0) of
        MinVersion when Version < MinVersion ->
            throw({key_list_error, key_list_rollback});
        _ ->
            ok
    end.

%% @private
verify_key_list(KeyList, #{list := #{expires_at := ExpiresAt}} = Decoded, Keys, Threshold, Now) ->
    signers(KeyList, Decoded, Keys) >= Threshold orelse
        throw({key_list_error, untrusted_key_list}),
    ExpiresAt =< Now andalso throw({key_list_error, {key_list_expired, ExpiresAt}}),
    ok.

%% @private
%% A threshold below 1 would accept a list that no root key signed
root_threshold(Opts) ->
    case maps:get(root_threshold, Opts, 1) of
        Threshold when is_integer(Threshold), Threshold >= 1 -> Threshold;
        Other -> erlang:error({bad_root_threshold, Other})
    end.

%% @private
%% How many different keys of `Keys' signed the list
signers(KeyList, #{payload := Payload, signatures := Signatures}, Keys) ->
    Prefix = prefix(KeyList),
    Message = <<Prefix/binary, Payload/binary>>,
    PublicKeys = lists:usort([PublicKey || #{public_key := PublicKey} <- Keys]),
    length([
        PublicKey
     || PublicKey <- PublicKeys,
        signed_by(
            Message, Signatures, [Key || #{public_key := Other} = Key <- Keys, Other =:= PublicKey]
        )
    ]).

%% @private
signed_key_list(KeyList, #{payload := Payload, signatures := Signatures}, Keys) ->
    Prefix = prefix(KeyList),
    signed_by(<<Prefix/binary, Payload/binary>>, Signatures, Keys).

%% @private
%% A list that can't be decoded gets the same error as one without a valid
%% signature
decode_key_list(Name, KeyLists) ->
    try
        {ok, SignedKeys} = gunzip(maps:get(Name, KeyLists), ?KEY_LIST_MAX_UNCOMPRESSED_SIZE),
        check_signature_entries(SignedKeys, 2),
        #{payload := Payload, signatures := Signatures} =
            r3_hex_pb_signed:decode_msg(SignedKeys, 'SignedKeys'),
        #{version := Version, expires_at := ExpiresAt} =
            List =
            case Name of
                intermediate -> decode_intermediate_keys(Payload);
                signing -> decode_signing_keys(Payload)
            end,
        true = is_integer(Version) andalso is_integer(ExpiresAt),
        %% A root key in another encoding wouldn't match the configured key
        %% that its status is for
        true = lists:all(fun root_key_encoding/1, maps:get(root_keys, List, [])),
        #{payload => Payload, signatures => Signatures, list => List}
    catch
        error:_ -> throw({key_list_error, untrusted_key_list})
    end.

%% @private
%% A root key that names one of the ECDSA algorithms is a key of it in the
%% accepted encoding. A key of another algorithm is skipped.
root_key_encoding(#{algorithm := Algorithm, public_key := PublicKey}) when
    Algorithm =:= 'KEY_ALGORITHM_ECDSA_P256_SHA256';
    Algorithm =:= 'KEY_ALGORITHM_ECDSA_P384_SHA384'
->
    public_key_algorithm(PublicKey) =:= {ok, Algorithm};
root_key_encoding(_Key) ->
    true.

%% @private
revoked(none, _Intermediate, _Signing) ->
    false;
revoked(#{intermediate := #{list := StoredIntermediate}, signing := none}, Intermediate, Signing) ->
    usable_public_keys(StoredIntermediate, #{}) -- usable_public_keys(Intermediate, Signing) =/= [];
revoked(
    #{intermediate := #{list := StoredIntermediate}, signing := #{list := StoredSigning}},
    Intermediate,
    Signing
) ->
    usable_public_keys(StoredIntermediate, StoredSigning) --
        usable_public_keys(Intermediate, Signing) =/= [].

%% @private
usable_public_keys(Intermediate, Signing) ->
    [
        {root, PublicKey}
     || #{public_key := PublicKey} = Key <- maps:get(root_keys, Intermediate, []),
        usable_root_key(Key)
    ] ++
        [
            {intermediate, PublicKey}
         || #{public_key := PublicKey} <- usable_keys(maps:get(intermediate_keys, Intermediate, []))
        ] ++
        [
            {signing, PublicKey}
         || #{public_key := PublicKey} <- usable_keys(maps:get(signing_keys, Signing, []))
        ].

%% @private
root_keys_retiring(RootKeys, Intermediate) ->
    Configured = [PublicKey || #{public_key := PublicKey} <- RootKeys],
    Listed = [
        Key
     || #{public_key := PublicKey} = Key <- maps:get(root_keys, Intermediate, []),
        lists:member(PublicKey, Configured)
    ],
    Active = [Key || #{status := 'KEY_ACTIVE'} = Key <- Listed],
    RetiresAt = [
        RetiresAt
     || #{status := 'KEY_RETIRING', retires_at := RetiresAt} <- Listed, is_integer(RetiresAt)
    ],
    #{
        root_keys_retiring => Active =:= [],
        retires_at =>
            case RetiresAt of
                [] -> undefined;
                _ -> lists:max(RetiresAt)
            end
    }.

%% @private
prefix(names) -> <<"hex-registry-names\n">>;
prefix(versions) -> <<"hex-registry-versions\n">>;
prefix(package) -> <<"hex-registry-package\n">>;
prefix(policy) -> <<"hex-registry-policy\n">>;
prefix(intermediate_keys) -> <<"hex-registry-intermediate-keys\n">>;
prefix(signing_keys) -> <<"hex-registry-signing-keys\n">>;
prefix(freshness) -> <<"hex-registry-freshness\n">>.

%% @private
rsa_sign_protobuf(Signed, none) ->
    Signed;
rsa_sign_protobuf(#{payload := Payload} = Signed, PrivateKey) ->
    Signed#{signature => sign(Payload, PrivateKey)}.

%% @private
signatures(Prefix, Payload, Keys) ->
    Message = <<Prefix/binary, Payload/binary>>,
    [signature(Message, Key) || Key <- Keys].

%% @private
%% A remote signer, such as a KMS, can return a signature that doesn't match
%% `public_key'. Clients reject a file with such a signature.
signature(Message, Key) ->
    PublicKey = public_key_der(Key),
    KeyId = crypto:hash(sha256, PublicKey),
    Signature = ecdsa_sign(Message, Key),
    Verified =
        case public_key_algorithm(PublicKey) of
            {ok, Algorithm} when is_binary(Signature) ->
                ecdsa_verify(Message, Signature, PublicKey, Algorithm);
            _ ->
                false
        end,
    case Verified of
        true -> #{key_id => KeyId, signature => Signature};
        false -> erlang:error({bad_signature, KeyId})
    end.

%% @private
ecdsa_sign(Message, #{sign := Sign}) ->
    Sign(Message);
ecdsa_sign(Message, #'ECPrivateKey'{parameters = {namedCurve, ?'secp256r1'}} = Key) ->
    public_key:sign(Message, sha256, Key);
ecdsa_sign(Message, #'ECPrivateKey'{parameters = {namedCurve, ?'secp384r1'}} = Key) ->
    public_key:sign(Message, sha384, Key).

%% @private
%% A message that can't be decoded gets the same error as one without a
%% valid signature
decode_and_verify('Signed' = MessageName, Binary, Prefix, Keys) ->
    try
        check_signature_entries(Binary, 3),
        r3_hex_pb_signed:decode_msg(Binary, MessageName)
    of
        #{payload := Payload, signatures := Signatures} when is_binary(Payload) ->
            case signed_by(<<Prefix/binary, Payload/binary>>, Signatures, Keys) of
                true -> {ok, Payload};
                false -> {error, bad_signature}
            end;
        _ ->
            {error, bad_signature}
    catch
        error:{gpb_error, _} -> {error, bad_signature}
    end.

%% @private
%% The signatures aren't signed, and the decoder builds a term for each
%% entry, so a message with more entries than a client verifies isn't
%% decoded. Raises the error of a message that can't be decoded.
check_signature_entries(Binary, Field) ->
    case signature_entries(Binary, (Field bsl 3) bor 2, 0) > ?MAX_SIGNATURES of
        true -> erlang:error({gpb_error, too_many_signatures});
        false -> ok
    end.

%% @private
%% Counts the fields with the key `Entry' at the top level of a message, up
%% to one more than the limit. A message that this can't read to its end
%% counts as over the limit, because the decoder skips some fields that this
%% doesn't read and decodes the entries after them.
signature_entries(_Binary, _Entry, Count) when Count > ?MAX_SIGNATURES ->
    Count;
signature_entries(<<>>, _Entry, Count) ->
    Count;
signature_entries(Binary, Entry, Count) ->
    case next_field(Binary) of
        {Entry, Rest} -> signature_entries(Rest, Entry, Count + 1);
        {_Other, Rest} -> signature_entries(Rest, Entry, Count);
        error -> ?MAX_SIGNATURES + 1
    end.

%% @private
%% The key of the first field of a message, which is its number and wire
%% type, and the bytes after the field
next_field(Binary) ->
    try
        {Key, Rest0} = varint(Binary),
        Rest =
            case Key band 7 of
                0 ->
                    {_Value, Rest1} = varint(Rest0),
                    Rest1;
                1 ->
                    <<_:8/binary, Rest1/binary>> = Rest0,
                    Rest1;
                2 ->
                    {Length, Rest1} = varint(Rest0),
                    <<_:Length/binary, Rest2/binary>> = Rest1,
                    Rest2;
                5 ->
                    <<_:4/binary, Rest1/binary>> = Rest0,
                    Rest1
            end,
        {Key, Rest}
    catch
        error:_ -> error
    end.

%% @private
varint(Binary) ->
    varint(Binary, 0, 0).

varint(<<1:1, Bits:7, Rest/binary>>, Shift, Value) when Shift < 64 ->
    varint(Rest, Shift + 7, Value bor (Bits bsl Shift));
varint(<<0:1, Bits:7, Rest/binary>>, Shift, Value) when Shift < 64 ->
    {Value bor (Bits bsl Shift), Rest}.

%% @private
usable_keys(Keys) ->
    [Key || #{status := 'KEY_ACTIVE'} = Key <- Keys].

%% @private
%% `KEY_RETIRING' is usable for root keys only, so this differs from
%% `usable_keys/1'.
usable_root_key(#{status := 'KEY_ACTIVE'}) -> true;
usable_root_key(#{status := 'KEY_RETIRING'}) -> true;
usable_root_key(_Key) -> false.

%% @private
%% The signatures aren't part of the signed payload, so anyone who passes a
%% file on can add entries, and each one costs a verification
signed_by(_Message, Signatures, _Keys) when length(Signatures) > ?MAX_SIGNATURES ->
    false;
signed_by(Message, Signatures, Keys) ->
    lists:any(
        fun(Key) ->
            lists:any(fun(Signature) -> valid_signature(Message, Signature, Key) end, Signatures)
        end,
        Keys
    ).

%% @private
valid_signature(
    Message,
    #{key_id := KeyId, signature := Signature},
    #{algorithm := Algorithm, public_key := PublicKey}
) when
    is_binary(KeyId),
    is_binary(Signature),
    is_binary(PublicKey),
    (Algorithm =:= 'KEY_ALGORITHM_ECDSA_P256_SHA256' orelse
        Algorithm =:= 'KEY_ALGORITHM_ECDSA_P384_SHA384')
->
    KeyId =:= crypto:hash(sha256, PublicKey) andalso
        ecdsa_verify(Message, Signature, PublicKey, Algorithm);
valid_signature(_Message, _Signature, _Key) ->
    false.

%% @private
%% The key has to be on the curve of its algorithm
ecdsa_verify(Message, Signature, PublicKey, Algorithm) ->
    try
        case ec_public_key(PublicKey) of
            {ok, 'KEY_ALGORITHM_ECDSA_P256_SHA256', ECPublicKey} when
                Algorithm =:= 'KEY_ALGORITHM_ECDSA_P256_SHA256'
            ->
                public_key:verify(Message, sha256, Signature, ECPublicKey);
            {ok, 'KEY_ALGORITHM_ECDSA_P384_SHA384', ECPublicKey} when
                Algorithm =:= 'KEY_ALGORITHM_ECDSA_P384_SHA384'
            ->
                public_key:verify(Message, sha384, Signature, ECPublicKey);
            _ ->
                false
        end
    catch
        error:_ -> false
    end.

%% @private
key(#'RSAPublicKey'{} = Key) ->
    {ok, Key};
key(#'RSAPrivateKey'{} = Key) ->
    {ok, Key};
key(Binary) when is_binary(Binary) ->
    case public_key:pem_decode(Binary) of
        [Entry | _] -> {ok, public_key:pem_entry_decode(Entry)};
        _ -> {error, bad_key}
    end.
