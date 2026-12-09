%% Requests through rebar_httpc_adapter to local HTTP servers that record the
%% headers of each request.
-module(rebar_httpc_adapter_SUITE).
-compile(export_all).
-include_lib("common_test/include/ct.hrl").
-include_lib("eunit/include/eunit.hrl").

-define(CREDENTIALS, #{<<"authorization">> => <<"key">>, <<"x-hex-otp">> => <<"123456">>}).

all() -> [cross_origin_redirect_drops_credentials, same_origin_redirect_keeps_credentials].

init_per_suite(Config) ->
    {ok, _} = application:ensure_all_started(inets),
    Config.

end_per_suite(_Config) ->
    ok.

cross_origin_redirect_drops_credentials(_Config) ->
    Other = start_server(fun(_Path) -> ok_response() end),
    Port = start_server(fun(_Path) -> redirect_response(url(Other, "/other")) end),
    ?assertMatch({ok, {200, _, <<"ok">>}},
                 rebar_httpc_adapter:request(get, url(Port, "/start"), ?CREDENTIALS,
                                             undefined, #{})),
    ?assertEqual(?CREDENTIALS, maps:with(maps:keys(?CREDENTIALS), received(Port))),
    ?assertEqual(#{}, maps:with(maps:keys(?CREDENTIALS), received(Other))).

same_origin_redirect_keeps_credentials(_Config) ->
    Port = start_server(fun(<<"/start">>) -> redirect_response(<<"/other">>);
                           (<<"/other">>) -> ok_response()
                        end),
    ?assertMatch({ok, {200, _, <<"ok">>}},
                 rebar_httpc_adapter:request(get, url(Port, "/start"), ?CREDENTIALS,
                                             undefined, #{})),
    ?assertEqual(?CREDENTIALS, maps:with(maps:keys(?CREDENTIALS), received(Port))),
    ?assertEqual(?CREDENTIALS, maps:with(maps:keys(?CREDENTIALS), received(Port))).

%% A server on 127.0.0.1 that sends each request's port and headers to the
%% test process and answers with the response that Respond gives for its path
start_server(Respond) ->
    Parent = self(),
    {ok, Listen} = gen_tcp:listen(0, [binary, {packet, http_bin}, {active, false},
                                      {ip, {127, 0, 0, 1}}]),
    {ok, Port} = inet:port(Listen),
    spawn_link(fun() -> accept(Listen, Port, Parent, Respond) end),
    Port.

accept(Listen, Port, Parent, Respond) ->
    {ok, Socket} = gen_tcp:accept(Listen),
    {ok, {http_request, _Method, {abs_path, Path}, _Version}} = gen_tcp:recv(Socket, 0),
    Parent ! {request, Port, read_headers(Socket, #{})},
    ok = gen_tcp:send(Socket, Respond(Path)),
    ok = gen_tcp:close(Socket),
    accept(Listen, Port, Parent, Respond).

read_headers(Socket, Headers) ->
    case gen_tcp:recv(Socket, 0) of
        {ok, {http_header, _, Name, _, Value}} ->
            Key = string:lowercase(iolist_to_binary(io_lib:format("~ts", [Name]))),
            read_headers(Socket, Headers#{Key => Value});
        {ok, http_eoh} ->
            Headers
    end.

received(Port) ->
    receive
        {request, Port, Headers} -> Headers
    after 5000 ->
        error({no_request, Port})
    end.

url(Port, Path) ->
    iolist_to_binary(["http://127.0.0.1:", integer_to_list(Port), Path]).

redirect_response(Location) ->
    ["HTTP/1.1 302 Found\r\nlocation: ", Location,
     "\r\ncontent-length: 0\r\nconnection: close\r\n\r\n"].

ok_response() ->
    "HTTP/1.1 200 OK\r\ncontent-length: 2\r\nconnection: close\r\n\r\nok".
