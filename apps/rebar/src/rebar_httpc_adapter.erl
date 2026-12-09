%% HTTP adapter for hex_core requests. It sends requests with hex_core's
%% httpc adapter, which follows redirects without sending credentials to
%% another origin and sets connect and request timeouts, using the SSL options
%% of rebar3 and failing every request when REBAR_OFFLINE is set.

-module(rebar_httpc_adapter).
-behaviour(r3_hex_http).
-export([request/5, request_to_file/6]).

%%====================================================================
%% API functions
%%====================================================================

request(Method, URI, ReqHeaders, Body, AdapterConfig) ->
    case os:getenv("REBAR_OFFLINE") of
        "1" ->
            {error, {offline, URI}};
        _ ->
            r3_hex_http_httpc:request(Method, URI, ReqHeaders, Body,
                                      httpc_config(URI, AdapterConfig))
    end.

request_to_file(Method, URI, ReqHeaders, Body, Filename, AdapterConfig) when is_binary(URI) ->
    case os:getenv("REBAR_OFFLINE") of
        "1" ->
            {error, {offline, URI}};
        _ ->
            r3_hex_http_httpc:request_to_file(Method, URI, ReqHeaders, Body, Filename,
                                              httpc_config(URI, AdapterConfig))
    end.

%%====================================================================
%% Internal functions
%%====================================================================

httpc_config(URI, AdapterConfig) ->
    AdapterConfig#{http_options => [{ssl, rebar_utils:ssl_opts(URI)}]}.
