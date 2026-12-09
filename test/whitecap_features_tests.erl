-module(whitecap_features_tests).
-include_lib("eunit/include/eunit.hrl").

-define(PORT, 18995).

features_test_() ->
    {setup,
        fun start/0,
        fun stop/1,
        [
            {"Request carries an arrival timestamp",
                fun received_timestamp/0},
            {"A body split across sends is assembled",
                fun split_body/0},
            {"HEAD answers without the body, then the next request",
                fun head_then_get/0},
            {"A body larger than one read is assembled",
                fun large_body/0},
            {"A huge Content-Length does not allocate the body up front",
                fun huge_content_length/0},
            {"A handler that raises is answered with 500",
                fun handler_crash/0},
            {"A slow handler is bounded by handler_timeout (504)",
                fun handler_timeout/0},
            {"A stalled request is bounded by request_timeout (408)",
                fun request_timeout/0}
        ]}.

start() ->
    application:stop(whitecap),
    application:set_env(whitecap, handler_timeout, 100),
    application:set_env(whitecap, keepalive_timeout, 5000),
    application:set_env(whitecap, request_timeout, 300),
    {ok, _} = application:ensure_all_started(whitecap),
    ok = whitecap:start_listeners(
        #{handler => feature_handler, port => ?PORT}, 1),
    ok.

stop(_) ->
    application:stop(whitecap),
    application:unset_env(whitecap, handler_timeout),
    application:unset_env(whitecap, keepalive_timeout),
    application:unset_env(whitecap, request_timeout).

received_timestamp() ->
    Before = os:system_time(),
    {ok, Resp} = req(<<"GET /received HTTP/1.1\r\nHost: x\r\n\r\n">>),
    After = os:system_time(),
    ?assertMatch(<<"HTTP/1.1 200 OK", _/binary>>, Resp),
    Received = binary_to_integer(body_of(Resp)),
    ?assert(Before =< Received andalso Received =< After).

split_body() ->
    {ok, S} = gen_tcp:connect("127.0.0.1", ?PORT,
        [binary, {active, false}], 1000),
    ok = gen_tcp:send(S, <<"POST /echo HTTP/1.1\r\nHost: x\r\n",
                           "Content-Length: 10\r\n\r\nhel">>),
    timer:sleep(50),
    ok = gen_tcp:send(S, <<"loworld">>),
    {ok, Resp} = gen_tcp:recv(S, 0, 1000),
    gen_tcp:close(S),
    ?assertEqual(<<"helloworld">>, body_of(Resp)).

head_then_get() ->
    {ok, S} = gen_tcp:connect("127.0.0.1", ?PORT,
        [binary, {active, false}], 1000),
    ok = gen_tcp:send(S, <<"HEAD /hello HTTP/1.1\r\nHost: x\r\n\r\n",
                           "GET /hello HTTP/1.1\r\nHost: x\r\n\r\n">>),
    Head = <<"HTTP/1.1 200 OK\r\nContent-Length: 5\r\n\r\n">>,
    Expected = <<Head/binary, Head/binary, "hello">>,
    ?assertEqual({ok, Expected}, gen_tcp:recv(S, byte_size(Expected), 1000)),
    ?assertEqual({error, timeout}, gen_tcp:recv(S, 0, 100)),
    gen_tcp:close(S).

large_body() ->
    Body = binary:copy(<<"0123456789abcdef">>, 20000),
    {ok, S} = gen_tcp:connect("127.0.0.1", ?PORT,
        [binary, {active, false}], 1000),
    ok = gen_tcp:send(S, [<<"POST /echo HTTP/1.1\r\nHost: x\r\n",
        "Content-Length: ">>, integer_to_binary(byte_size(Body)),
        <<"\r\n\r\n">>, Body]),
    Resp = recv_until(S, <<>>, byte_size(Body)),
    gen_tcp:close(S),
    ?assertEqual(Body, body_of(Resp)).

huge_content_length() ->
    {ok, S} = gen_tcp:connect("127.0.0.1", ?PORT,
        [binary, {active, false}], 1000),
    Before = erlang:memory(binary),
    ok = gen_tcp:send(S, <<"POST /echo HTTP/1.1\r\nHost: x\r\n",
                           "Content-Length: 1000000000\r\n\r\na">>),
    timer:sleep(50),
    ok = gen_tcp:send(S, <<"b">>),
    timer:sleep(50),
    Grown = erlang:memory(binary) - Before,
    gen_tcp:close(S),
    ?assert(Grown < 10000000).

handler_crash() ->
    {ok, Resp} = req(<<"GET /crash HTTP/1.1\r\nHost: x\r\n\r\n">>),
    ?assertMatch(<<"HTTP/1.1 500 Internal Server Error", _/binary>>, Resp).

handler_timeout() ->
    {ok, Resp} = req(<<"GET /slow HTTP/1.1\r\nHost: x\r\n\r\n">>),
    ?assertMatch(<<"HTTP/1.1 504 Gateway Timeout", _/binary>>, Resp).

request_timeout() ->
    {ok, S} = gen_tcp:connect("127.0.0.1", ?PORT,
        [binary, {active, false}], 1000),
    %% A request line with no terminating blank line; the connection is
    %% past idle, so request_timeout (not keepalive_timeout) applies.
    ok = gen_tcp:send(S, <<"GET / HTTP/1.1\r\nHost: x\r\n">>),
    {ok, Resp} = gen_tcp:recv(S, 0, 2000),
    gen_tcp:close(S),
    ?assertMatch(<<"HTTP/1.1 408 Request Timeout", _/binary>>, Resp).

%% private
req(Bytes) ->
    {ok, S} = gen_tcp:connect("127.0.0.1", ?PORT,
        [binary, {active, false}], 1000),
    ok = gen_tcp:send(S, Bytes),
    Resp = gen_tcp:recv(S, 0, 1000),
    gen_tcp:close(S),
    Resp.

recv_until(S, Acc, BodySize) ->
    case binary:split(Acc, <<"\r\n\r\n">>) of
        [_Head, Body] when byte_size(Body) >= BodySize ->
            Acc;
        _ ->
            {ok, Data} = gen_tcp:recv(S, 0, 1000),
            recv_until(S, <<Acc/binary, Data/binary>>, BodySize)
    end.

body_of(Resp) ->
    [_Head, Body] = binary:split(Resp, <<"\r\n\r\n">>),
    Body.
