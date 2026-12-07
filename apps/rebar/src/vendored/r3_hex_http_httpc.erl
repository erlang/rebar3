%% Vendored from hex_core v0.22.0, do not edit manually

%% @doc
%% httpc-based implementation of {@link r3_hex_http} contract.
%%
%% Configuration keys:
%%
%% * `profile' - the name of the profile, defaults to `default'. See
%%    {@link httpc:set_options/2} for more information on setting
%%    options on profiles.
%%
%% * `http_options' - a list of HTTP options, defaults to `[]'. See
%%   {@link httpc:request/5} for a list of available HTTP options. Without
%%   a `connect_timeout' option a connection attempt fails after 15 seconds,
%%   and without a `timeout' option a request fails after 5 minutes. Without
%%   an `{ssl, SslOpts}' option, HTTPS requests verify the server certificate
%%   against the CA certificates from `public_key:cacerts_get/0', and fail with
%%   `{error, {cacerts_unavailable, Reason}}' when those can't be loaded,
%%   which is always the case on OTP 24.

-module(r3_hex_http_httpc).
-behaviour(r3_hex_http).
-export([request/5, request_to_file/6]).
-ifdef(TEST).
-export([http_options/3, httpc_options/1]).
-endif.

-define(REDIRECTS, 3).
-define(CONNECT_TIMEOUT, 15000).
-define(TIMEOUT, 300000).

%%====================================================================
%% API functions
%%====================================================================

request(Method, URI, ReqHeaders, Body, AdapterConfig) when is_binary(URI) ->
    redirect(Method, URI, ReqHeaders, ?REDIRECTS, fun(URI2, ReqHeaders2) ->
        do_request(Method, URI2, ReqHeaders2, Body, AdapterConfig)
    end).

request_to_file(Method, URI, ReqHeaders, Body, Filename, AdapterConfig) when is_binary(URI) ->
    redirect(Method, URI, ReqHeaders, ?REDIRECTS, fun(URI2, ReqHeaders2) ->
        do_request_to_file(Method, URI2, ReqHeaders2, Body, Filename, AdapterConfig)
    end).

%%====================================================================
%% Internal functions
%%====================================================================

%% @private
do_request(Method, URI, ReqHeaders, Body, AdapterConfig) ->
    Profile = maps:get(profile, AdapterConfig, default),
    case http_options(URI, AdapterConfig) of
        {ok, HTTPOptions0} ->
            HTTPOptions = httpc_options(HTTPOptions0),
            Request = build_request(URI, ReqHeaders, Body),
            case httpc:request(Method, Request, HTTPOptions, [{body_format, binary}], Profile) of
                {ok, {{_, StatusCode, _}, RespHeaders, RespBody}} ->
                    RespHeaders2 = load_headers(RespHeaders),
                    {ok, {StatusCode, RespHeaders2, RespBody}};
                {error, Reason} ->
                    {error, Reason}
            end;
        {error, Reason} ->
            {error, Reason}
    end.

%% @private
do_request_to_file(Method, URI, ReqHeaders, Body, Filename, AdapterConfig) ->
    Profile = maps:get(profile, AdapterConfig, default),
    case http_options(URI, AdapterConfig) of
        {ok, HTTPOptions0} ->
            HTTPOptions = httpc_options(HTTPOptions0),
            Request = build_request(URI, ReqHeaders, Body),
            case
                httpc:request(
                    Method,
                    Request,
                    HTTPOptions,
                    [{sync, false}, {stream, self}],
                    Profile
                )
            of
                {ok, RequestId} ->
                    stream_to_file(RequestId, Filename);
                {error, Reason} ->
                    {error, Reason}
            end;
        {error, Reason} ->
            {error, Reason}
    end.

%% @private
%% Follows the redirect of a GET request, at most `Redirects' times. The
%% response to any other method is returned as it is, so a request body is
%% sent to the URI of the request only.
redirect(Method, URI, ReqHeaders, Redirects, Request) ->
    case Request(URI, ReqHeaders) of
        {ok, Response} ->
            case redirect_location(Method, URI, Response) of
                {ok, Location} when Redirects > 0 ->
                    ReqHeaders2 = redirect_headers(ReqHeaders, URI, Location),
                    redirect(Method, Location, ReqHeaders2, Redirects - 1, Request);
                {ok, _Location} ->
                    {error, too_many_redirects};
                error ->
                    {ok, Response}
            end;
        {error, Reason} ->
            {error, Reason}
    end.

%% @private
redirect_location(get, URI, Response) ->
    Status = element(1, Response),
    RespHeaders = element(2, Response),
    case lists:member(Status, [301, 302, 303, 307, 308]) of
        true ->
            case maps:find(<<"location">>, RespHeaders) of
                {ok, Location} ->
                    case uri_string:resolve(Location, URI) of
                        Resolved when is_binary(Resolved) -> {ok, Resolved};
                        _ -> error
                    end;
                error ->
                    error
            end;
        false ->
            error
    end;
redirect_location(_Method, _URI, _Response) ->
    error.

%% @private
%% Credentials are sent to the scheme, host and port of the request only.
redirect_headers(ReqHeaders, URI, Location) ->
    case origin(URI) =:= origin(Location) of
        true ->
            ReqHeaders;
        false ->
            maps:filter(
                fun(Name, _Value) ->
                    not lists:member(string:lowercase(Name), [
                        <<"authorization">>, <<"x-hex-otp">>
                    ])
                end,
                ReqHeaders
            )
    end.

%% @private
origin(URI) ->
    case uri_string:parse(URI) of
        #{scheme := Scheme0, host := Host} = Parsed ->
            Scheme = string:lowercase(Scheme0),
            {Scheme, string:lowercase(Host), maps:get(port, Parsed, default_port(Scheme))};
        _ ->
            URI
    end.

%% @private
default_port(<<"https">>) -> 443;
default_port(<<"http">>) -> 80;
default_port(_Scheme) -> undefined.

%% @private
httpc_options(HTTPOptions0) ->
    HTTPOptions = [{autoredirect, false} | proplists:delete(autoredirect, HTTPOptions0)],
    Defaults = [{connect_timeout, ?CONNECT_TIMEOUT}, {timeout, ?TIMEOUT}],
    HTTPOptions ++
        [Default || {Key, _} = Default <- Defaults, not proplists:is_defined(Key, HTTPOptions)].

%% @private
%% httpc streams 200/206 responses as messages and returns non-2xx as
%% a normal response tuple. stream_start includes the response headers.
stream_to_file(RequestId, Filename) ->
    receive
        {http, {RequestId, stream_start, Headers}} ->
            {ok, File} = file:open(Filename, [write, binary]),
            case stream_body(RequestId, File) of
                ok ->
                    ok = file:close(File),
                    {ok, {200, load_headers(Headers)}};
                {error, Reason} ->
                    ok = file:close(File),
                    {error, Reason}
            end;
        {http, {RequestId, {{_, StatusCode, _}, RespHeaders, _RespBody}}} ->
            {ok, {StatusCode, load_headers(RespHeaders)}};
        {http, {RequestId, {error, Reason}}} ->
            {error, Reason}
    end.

%% @private
stream_body(RequestId, File) ->
    receive
        {http, {RequestId, stream, BinBodyPart}} ->
            ok = file:write(File, BinBodyPart),
            stream_body(RequestId, File);
        {http, {RequestId, stream_end, _Headers}} ->
            ok;
        {http, {RequestId, {error, Reason}}} ->
            {error, Reason}
    end.

%% @private
http_options(URI, AdapterConfig) ->
    http_options(URI, AdapterConfig, fun public_key:cacerts_get/0).

%% @private
%% Requests that aren't plain HTTP verify the server certificate unless
%% http_options has an ssl option list. httpc reads the scheme without
%% regard to case. Without the CA certificates the request fails, because
%% httpc's ssl defaults before OTP 26 don't verify the server certificate.
http_options(URI, AdapterConfig, GetCACerts) ->
    HTTPOptions0 = maps:get(http_options, AdapterConfig, []),

    case plain_http(URI) orelse has_ssl_options(HTTPOptions0) of
        true ->
            {ok, HTTPOptions0};
        false ->
            try GetCACerts() of
                CACerts ->
                    SSLOpts = [
                        {verify, verify_peer},
                        {cacerts, CACerts},
                        {depth, 3},
                        {customize_hostname_check, [
                            {match_fun, public_key:pkix_verify_hostname_match_fun(https)}
                        ]}
                    ],
                    {ok, [{ssl, SSLOpts} | proplists:delete(ssl, HTTPOptions0)]}
            catch
                _:Reason ->
                    {error, {cacerts_unavailable, Reason}}
            end
    end.

%% @private
plain_http(URI) ->
    case uri_string:parse(URI) of
        #{scheme := Scheme} -> string:lowercase(Scheme) =:= <<"http">>;
        _ -> false
    end.

%% @private
has_ssl_options(HTTPOptions) ->
    case lists:keyfind(ssl, 1, HTTPOptions) of
        {ssl, SSLOpts} when is_list(SSLOpts) -> true;
        _ -> false
    end.

%% @private
build_request(URI, ReqHeaders, Body) ->
    build_request2(binary_to_list(URI), dump_headers(ReqHeaders), Body).

%% @private
build_request2(URI, ReqHeaders, undefined) ->
    {URI, ReqHeaders};
build_request2(URI, ReqHeaders, {ContentType, Body}) ->
    {URI, ReqHeaders, ContentType, Body}.

%% @private
dump_headers(Map) ->
    maps:fold(
        fun(K, V, Acc) ->
            [{binary_to_list(K), binary_to_list(V)} | Acc]
        end,
        [],
        Map
    ).

%% @private
load_headers(List) ->
    lists:foldl(
        fun({K, V}, Acc) ->
            maps:put(list_to_binary(K), list_to_binary(V), Acc)
        end,
        #{},
        List
    ).
