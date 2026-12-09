-module(whitecap_handler_tests).
-include_lib("eunit/include/eunit.hrl").

known_status_test() ->
    ?assertEqual(<<"HTTP/1.1 200 OK\r\nContent-Length: 2\r\n\r\nok">>,
        response(200, <<"ok">>)).

custom_reason_test() ->
    ?assertEqual(<<"HTTP/1.1 429 Too Many Requests\r\nContent-Length: 0\r\n\r\n">>,
        response({429, <<"Too Many Requests">>}, <<>>)).

unknown_status_test() ->
    ?assertEqual(<<"HTTP/1.1 503 \r\nContent-Length: 0\r\n\r\n">>,
        response(503, <<>>)).

%% private
response(Status, Body) ->
    iolist_to_binary(whitecap_handler:response(Status, [], Body)).
