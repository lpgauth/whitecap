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

no_content_drops_body_test() ->
    ?assertEqual(<<"HTTP/1.1 204 No Content\r\n\r\n">>,
        response(204, <<"dropped">>)),
    ?assertEqual(<<"HTTP/1.1 204 Nothing\r\n\r\n">>,
        response({204, <<"Nothing">>}, <<"dropped">>)).

informational_drops_body_test() ->
    ?assertEqual(<<"HTTP/1.1 103 \r\n\r\n">>, response(103, <<"dropped">>)).

not_modified_keeps_length_test() ->
    ?assertEqual(<<"HTTP/1.1 304 \r\nContent-Length: 7\r\n\r\n">>,
        response(304, <<"dropped">>)).

head_keeps_length_test() ->
    ?assertEqual(<<"HTTP/1.1 200 OK\r\nContent-Length: 7\r\n\r\n">>,
        iolist_to_binary(whitecap_handler:response(200, [], <<"dropped">>, head))).

%% private
response(Status, Body) ->
    iolist_to_binary(whitecap_handler:response(Status, [], Body)).
