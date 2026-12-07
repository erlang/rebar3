%% Vendored from hex_core v0.22.0, do not edit manually

%% @doc
%% `hex_core' entrypoint module.
%%
%% === Config ===
%%
%% Most functions in the `hex_core' API takes a configuration. The configuration sets things
%% like HTTP client to use, and API and repository URL. Some of these configuration options
%% will likely be static for your application and some may change depending on the function
%% you call.
%%
%% === Options ===
%%
%% * `api_key' - Authentication key used when accessing the HTTP API.
%%
%% * `api_otp' - TOTP (Time-based One-Time Password) code for two-factor authentication.
%%   When using OAuth tokens, write operations require 2FA if the user has it enabled.
%%   If required, the server returns one of:
%%   - `{error, otp_required}' - Retry the request with a 6-digit TOTP code in this option
%%   - `{error, invalid_totp}' - The provided TOTP code was incorrect, retry with correct code
%%   - `{ok, {403, _, #{<<"message">> => <<"Two-factor authentication must be enabled for API write access">>}}}' - User must enable 2FA first
%%   - `{ok, {429, _, _}}' - Too many failed TOTP attempts, rate limited
%%   API keys do not require TOTP validation.
%%
%% * `api_organization' - Name of the organization endpoint in the API, this should
%%   for example be set when accessing key for a specific organization.
%%
%% * `api_repository' - Name of the repository endpoint in the API, this should
%%   for example be set when accessing packages from a specific repository.
%%
%% * `api_url' - URL to the HTTP API (default: `https://hex.pm/api').
%%
%% * `http_adapter' - A tuple of a callback module and its configuration used
%%   for HTTP requests (default: `{r3_hex_http_httpc, #{profile => default}}'). See
%%   {@link r3_hex_http} and {@link r3_hex_http_httpc} for more information.
%%
%% * `http_etag' - Sets the `if-none-match' HTTP header with the given value to do a
%%   conditional HTTP request.
%%
%% * `http_user_agent_fragment' - Will be appended to the `user-agent' HTTP header (default: `<<"(httpc)">>').
%%
%% * `repo_key' - Authentication key used when accessing the repository.
%%
%% * `repo_name' - Name of the repository, used for verifying the repository signature
%%   authenticity (default: `hexpm').
%%
%% * `repo_public_key' - Public key used to verify the repository signature
%%   of a repository without root keys. It is only read when `repo_root_keys'
%%   is `undefined' (default: `undefined').
%%
%% * `repo_root_keys' - List of PEM-encoded root public keys, ECDSA P-256 or
%%   P-384. When set, registry
%%   resources are verified with the key lists in `repo_key_lists' and
%%   `repo_public_key' isn't used. A repository that is verified with
%%   `repo_public_key' sets this to `undefined', and a repository with root
%%   keys of its own also sets `repo_root_threshold' and
%%   `repo_min_key_list_version' (defaults to the hexpm root keys
%%   `https://hex.pm/docs/public_keys').
%%
%% * `repo_key_lists' - The key lists that {@link r3_hex_repo:update_key_lists/1}
%%   returned, a map with the keys `intermediate' and `signing'. The caller
%%   stores them between calls (default: `undefined').
%%
%% * `repo_payload_hash' - The payload hash of the cached resource that
%%   `http_etag' is for, as a `200' response of a repository with root keys
%%   gave it in the `x-hex-payload-hash' entry of its headers. The freshness
%%   header of a `304' response is checked against it (default: `undefined').
%%   A `200' and a `304' response of a repository with freshness keys also
%%   have `x-hex-freshness-expires', the Unix time until which the freshness
%%   header is valid. A caller that uses the cached resource after a failed
%%   request does so only until that time.
%%
%% * `repo_root_threshold' - How many different root keys of `repo_root_keys'
%%   have to sign the intermediate key list. Required when `repo_root_keys' is
%%   set (defaults to `2', the threshold of the hexpm root keys).
%%
%% * `repo_min_key_list_version' - The lowest version of the intermediate key
%%   list that is accepted, from the repository and in `repo_key_lists'.
%%   `0' for a repository whose config doesn't set it (defaults to `3', for
%%   the hexpm root keys).
%%
%% * `repo_url' - URL to the repository (default: `https://repo.hex.pm').
%%
%% * `repo_organization' - Name of the organization repository, appends `/repos/:name'
%%    to the repository URL and overrides the `repo_name' option.
%%
%% * `repo_verify' - If `true' will verify the repository signature (default: `true').
%%
%% * `repo_verify_origin' - If `true' will verify the repository signature origin,
%%   requires protobuf messages as of hex_core v0.4.0 (default: `true').
%%
%% * `send_100_continue' - If `true' will send `Expect: 100-continue' header for
%%   publish operations. This allows the server to validate authentication and
%%   authorization before the client sends the request body (default: `true').
%%
%% * `tarball_max_size' - Maximum size of package tarball, defaults to
%%   `16_777_216' (16 MiB). Set to `infinity' to not enforce the limit.
%%
%% * `tarball_max_uncompressed_size' - Maximum size of uncompressed package tarball, defaults to
%%   `134_217_728' (128 MiB). Set to `infinity' to not enforce the limit.
%%
%% * `tarball_files_root' - Root directory for source files when creating tarballs.
%%   Filesystem source paths must resolve inside this root after following symlinks.
%%   Relative source paths are resolved from this root and absolute source paths must be
%%   inside it (default: `"."').
%%
%% * `docs_tarball_max_size' - Maximum size of docs tarball, defaults to
%%   `16_777_216' (16 MiB). Set to `infinity' to not enforce the limit.
%%
%% * `docs_tarball_max_uncompressed_size' - Maximum size of uncompressed docs tarball, defaults to
%%   `134_217_728' (128 MiB). Set to `infinity' to not enforce the limit.
%%
%% * `registry_max_uncompressed_size' - Maximum size of a decompressed registry resource,
%%   checked before its signature is verified, defaults to `16_777_216' (16 MiB). Set to
%%   `infinity' to not enforce the limit.
%%
%% * `metadata_fields' - Either `all' or a list of metadata.config keys (binaries) to read.
%%   When set to a list, the metadata decoder streams past unrequested fields without
%%   buffering their tokens, which keeps peak memory bounded for packages with very
%%   large fields like `<<"files">>'. Defaults to `all'.
%%
%% * `workload_identity_audience' - The OIDC audience Workload Identity requests
%%   the CI job's token for. The audience the API advertises must be this one, so
%%   the configured API can't get a token for another service that accepts the
%%   job's tokens (default: `hexpm').

-module(r3_hex_core).
-export([default_config/0]).

-export_type([config/0]).

%% https://hex.pm/docs/public_keys
-define(HEXPM_ROOT_KEYS, [
    <<
        "-----BEGIN PUBLIC KEY-----\n"
        "MHYwEAYHKoZIzj0CAQYFK4EEACIDYgAEnlCjUIrDO5cr8pFCWnWKpCRZisCheOTn\n"
        "t62BsIIsE5TOoP9jcwJ1wmGOEaXN28gbhamkBoItm0APbxkRbcdgTxZdtbFkvOAF\n"
        "/vq9dmxjPja7cz64AVjQn0dXuObgIMLi\n"
        "-----END PUBLIC KEY-----\n"
    >>,
    <<
        "-----BEGIN PUBLIC KEY-----\n"
        "MHYwEAYHKoZIzj0CAQYFK4EEACIDYgAE4dKUMP5hteBmf4XrZi8ELqDiLkO38ww5\n"
        "UOPoig+LvpHBXnDgVG7fOMWmgP7FFJaV7dOxCYdEGrVRhZYybVpZCfhUzpfIcJPs\n"
        "cZ1e9DG67fltCDpSzUU1PPx5+5bI9cf3\n"
        "-----END PUBLIC KEY-----\n"
    >>,
    <<
        "-----BEGIN PUBLIC KEY-----\n"
        "MHYwEAYHKoZIzj0CAQYFK4EEACIDYgAE+J4+nS1KQoGW2+Y7/ZaHpqbKPAfHZNp2\n"
        "FXg7GTEzrvGgP7eo0NM9MEv5yxD2IsAPw9Rtz+URpS2GZcXMg6ETIr01MfZkTX4j\n"
        "CbRfoN0A1dYcYoroPyj4rIi/PV2+2HxW\n"
        "-----END PUBLIC KEY-----\n"
    >>
]).

-type config() :: #{
    api_key => binary() | undefined,
    api_otp => binary() | undefined,
    api_organization => binary() | undefined,
    api_repository => binary() | undefined,
    api_url => binary(),
    http_adapter => {module(), map()},
    http_etag => binary() | undefined,
    http_headers => map(),
    http_user_agent_fragment => binary(),
    repo_key => binary() | undefined,
    repo_name => binary(),
    repo_public_key => binary() | undefined,
    repo_root_keys => [binary()] | undefined,
    repo_key_lists => #{intermediate := binary(), signing := binary()} | undefined,
    repo_root_threshold => pos_integer(),
    repo_min_key_list_version => non_neg_integer(),
    repo_payload_hash => binary() | undefined,
    repo_url => binary(),
    repo_organization => binary() | undefined,
    repo_verify => boolean(),
    repo_verify_origin => boolean(),
    send_100_continue => boolean(),
    tarball_files_root => file:filename(),
    tarball_max_size => pos_integer() | infinity,
    tarball_max_uncompressed_size => pos_integer() | infinity,
    docs_tarball_max_size => pos_integer() | infinity,
    docs_tarball_max_uncompressed_size => pos_integer() | infinity,
    registry_max_uncompressed_size => pos_integer() | infinity,
    metadata_fields => all | [binary()],
    trusted => boolean(),
    oauth_exchange => boolean(),
    oauth_exchange_url => binary() | undefined,
    cli_auth_callbacks => r3_hex_cli_auth:callbacks() | undefined,
    workload_identity_audience => binary()
}.

-spec default_config() -> config().
default_config() ->
    #{
        api_key => undefined,
        api_otp => undefined,
        api_organization => undefined,
        api_repository => undefined,
        api_url => <<"https://hex.pm/api">>,
        http_adapter => {r3_hex_http_httpc, #{profile => default}},
        http_etag => undefined,
        http_headers => #{},
        http_user_agent_fragment => <<"(httpc)">>,
        repo_key => undefined,
        repo_name => <<"hexpm">>,
        repo_public_key => undefined,
        repo_root_keys => ?HEXPM_ROOT_KEYS,
        repo_key_lists => undefined,
        repo_root_threshold => 2,
        repo_min_key_list_version => 3,
        repo_payload_hash => undefined,
        repo_url => <<"https://repo.hex.pm">>,
        repo_organization => undefined,
        repo_verify => true,
        repo_verify_origin => true,
        send_100_continue => true,
        tarball_files_root => ".",
        tarball_max_size => 16 * 1024 * 1024,
        tarball_max_uncompressed_size => 128 * 1024 * 1024,
        docs_tarball_max_size => 16 * 1024 * 1024,
        docs_tarball_max_uncompressed_size => 128 * 1024 * 1024,
        registry_max_uncompressed_size => 16 * 1024 * 1024,
        metadata_fields => all,
        trusted => true,
        oauth_exchange => true,
        oauth_exchange_url => undefined,
        cli_auth_callbacks => undefined,
        workload_identity_audience => <<"hexpm">>
    }.
