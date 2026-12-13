-module(whitecap_protocol_tests).

%% The public header must not define macros that clash with a user's.
-define(APP, whitecap_protocol_tests).
-define(CHILD, child).
-include_lib("whitecap/include/whitecap.hrl").
-include_lib("eunit/include/eunit.hrl").

request_test() ->
    Get = <<"GET / HTTP/1.1\r\nHost: 127.0.0.1:8080\r\n",
        "User-Agent: curl/7.54.0\r\n\r\n">>,

    ?assertEqual({ok, #whitecap_req {
        state = done,
        verb = get,
        path = <<"/">>,
        headers = [
            <<"Host: 127.0.0.1:8080">>,
            <<"User-Agent: curl/7.54.0">>
        ]}, <<>>}, whitecap_protocol:request(Get)),

    Post = <<"POST /hello HTTP/1.1\r\nHost: 127.0.0.1:8080\r\n",
        "User-Agent: curl/7.54.0\r\nContent-Length: 5\r\n\r\nhello">>,

    ?assertEqual({ok, #whitecap_req {
        state = done,
        verb = post,
        path = <<"/hello">>,
        headers = [
            <<"Host: 127.0.0.1:8080">>,
            <<"User-Agent: curl/7.54.0">>,
            <<"Content-Length: 5">>
        ],
        content_length = 5,
        body = <<"hello">>
    }, <<>>}, whitecap_protocol:request(Post)).

head_test() ->
    Head = <<"HEAD /probe HTTP/1.1\r\nHost: x\r\n\r\n">>,
    ?assertMatch({ok, #whitecap_req {state = done, verb = head,
        path = <<"/probe">>}, <<>>}, whitecap_protocol:request(Head)).

put_test() ->
    Put = <<"PUT /resource HTTP/1.1\r\nContent-Length: 3\r\n\r\nabc">>,
    ?assertMatch({ok, #whitecap_req {state = done, verb = put,
        content_length = 3, body = <<"abc">>}, <<>>},
        whitecap_protocol:request(Put)).

content_length_zero_test() ->
    Post = <<"POST /x HTTP/1.1\r\nContent-Length: 0\r\n\r\n">>,
    ?assertMatch({ok, #whitecap_req {state = done, content_length = 0,
        body = undefined}, <<>>}, whitecap_protocol:request(Post)).

pipelined_test() ->
    Two = <<"GET /a HTTP/1.1\r\nHost: x\r\n\r\n",
            "GET /b HTTP/1.1\r\nHost: x\r\n\r\n">>,
    {ok, Req1, Rest1} = whitecap_protocol:request(Two),
    ?assertMatch(#whitecap_req {verb = get, path = <<"/a">>}, Req1),
    {ok, Req2, Rest2} = whitecap_protocol:request(Rest1),
    ?assertMatch(#whitecap_req {verb = get, path = <<"/b">>}, Req2),
    ?assertEqual(<<>>, Rest2).

no_headers_test() ->
    ?assertEqual({ok, #whitecap_req {state = done, verb = get,
        path = <<"/">>, headers = []}, <<>>},
        whitecap_protocol:request(<<"GET / HTTP/1.1\r\n\r\n">>)).

no_headers_pipelined_test() ->
    Two = <<"GET /a HTTP/1.1\r\n\r\nGET /b HTTP/1.1\r\nHost: x\r\n\r\n">>,
    {ok, Req1, Rest1} = whitecap_protocol:request(Two),
    ?assertMatch(#whitecap_req {path = <<"/a">>, headers = []}, Req1),
    {ok, Req2, <<>>} = whitecap_protocol:request(Rest1),
    ?assertMatch(#whitecap_req {path = <<"/b">>,
        headers = [<<"Host: x">>]}, Req2).

no_headers_partial_test() ->
    ?assertEqual({error, not_enough_data},
        whitecap_protocol:request(<<"GET / HTTP/1.1\r\n\r">>)).

partial_request_line_test() ->
    ?assertEqual({error, not_enough_data},
        whitecap_protocol:request(<<"GET /">>)).

partial_headers_test() ->
    ?assertEqual({error, not_enough_data},
        whitecap_protocol:request(<<"GET / HTTP/1.1\r\nHost: x\r\n">>)).

partial_header_line_test() ->
    ?assertEqual({error, not_enough_data},
        whitecap_protocol:request(<<"GET / HTTP/1.1\r\nHost: x\r\nUser-Ag">>)).

partial_body_test() ->
    Prefix = <<"POST /x HTTP/1.1\r\nContent-Length: 10\r\n\r\nhel">>,
    BinPatterns = whitecap_protocol:bin_patterns(),
    {ok, Req, Rest} = whitecap_protocol:request(Prefix, BinPatterns),
    ?assertMatch(#whitecap_req {state = body, content_length = 10}, Req),
    ?assertEqual(<<"hel">>, Rest),

    {ok, Req2, <<>>} = whitecap_protocol:request(<<Rest/binary, "loworld">>,
        Req, BinPatterns),
    ?assertMatch(#whitecap_req {state = done, body = <<"helloworld">>}, Req2).

%% The parser splits the head one window at a time. Thus the test
%% changes the head length through all the window sizes.
head_length_test() ->
    lists:foreach(fun (N) ->
        Pad = <<"X-Pad: ", (binary:copy(<<"p">>, N))/binary>>,

        Get = <<"GET /a HTTP/1.1\r\nHost: x\r\n", Pad/binary,
            "\r\nAccept: */*\r\n\r\n">>,
        ?assertEqual({ok, #whitecap_req {
            state = done,
            verb = get,
            path = <<"/a">>,
            headers = [<<"Host: x">>, Pad, <<"Accept: */*">>]
        }, <<>>}, whitecap_protocol:request(Get)),

        Post = <<"POST /a HTTP/1.1\r\n", Pad/binary,
            "\r\nContent-Length: 4\r\n\r\nbodyGET">>,
        ?assertEqual({ok, #whitecap_req {
            state = done,
            verb = post,
            path = <<"/a">>,
            headers = [Pad, <<"Content-Length: 4">>],
            content_length = 4,
            body = <<"body">>
        }, <<"GET">>}, whitecap_protocol:request(Post))
    end, lists:seq(0, 1300)).

many_headers_test() ->
    Headers = [<<"X-", (integer_to_binary(N))/binary, ": v">>
        || N <- lists:seq(1, 300)],
    Lines = << <<Header/binary, "\r\n">> || Header <- Headers >>,
    lists:foreach(fun (Verb) ->
        Data = <<Verb/binary, " / HTTP/1.1\r\n", Lines/binary, "\r\n">>,
        {ok, Req, <<>>} = whitecap_protocol:request(Data),
        ?assertEqual(Headers, Req#whitecap_req.headers)
    end, [<<"GET">>, <<"PUT">>]).

long_lines_test() ->
    Path = <<"/", (binary:copy(<<"p">>, 3000))/binary>>,
    Cookie = <<"Cookie: ", (binary:copy(<<"c">>, 5000))/binary>>,
    lists:foreach(fun (Verb) ->
        Data = <<Verb/binary, " ", Path/binary, " HTTP/1.1\r\nHost: x\r\n",
            Cookie/binary, "\r\n", Cookie/binary, "\r\nAccept: */*\r\n\r\n">>,
        {ok, Req, <<>>} = whitecap_protocol:request(Data),
        ?assertEqual(Path, Req#whitecap_req.path),
        ?assertEqual([<<"Host: x">>, Cookie, Cookie, <<"Accept: */*">>],
            Req#whitecap_req.headers)
    end, [<<"GET">>, <<"POST">>]).

crlf_in_body_test() ->
    Body = <<"a\r\nb\r\n\r\nc\r\n">>,
    Next = <<"GET /next HTTP/1.1\r\n\r\n">>,
    Post = <<"POST /x HTTP/1.1\r\nContent-Length: 11\r\n\r\n",
        Body/binary, Next/binary>>,
    {ok, Req, Rest} = whitecap_protocol:request(Post),
    ?assertMatch(#whitecap_req {state = done, body = Body}, Req),
    ?assertEqual(Next, Rest),

    {ok, Req2, Rest2} = whitecap_protocol:request(
        <<"GET /x HTTP/1.1\r\nContent-Length: 11\r\n\r\n", Body/binary>>),
    ?assertMatch(#whitecap_req {state = done, body = Body}, Req2),
    ?assertEqual(<<>>, Rest2).

every_prefix_test() ->
    Head = <<"POST /hello HTTP/1.1\r\nHost: 127.0.0.1:8080\r\nUser-Agent: ",
        (binary:copy(<<"u">>, 600))/binary, "\r\nContent-Length: 5\r\n\r\n">>,
    Data = <<Head/binary, "hello">>,
    lists:foreach(fun (N) ->
        <<Prefix:N/binary, _/binary>> = Data,
        Result = whitecap_protocol:request(Prefix),
        case N of
            _ when N < byte_size(Head) ->
                ?assertEqual({error, not_enough_data}, Result);
            _ when N < byte_size(Data) ->
                {ok, Req, Rest} = Result,
                ?assertMatch(#whitecap_req {state = body}, Req),
                ?assertEqual(<<Head/binary, Rest/binary>>, Prefix);
            _ ->
                ?assertMatch({ok, #whitecap_req {state = done,
                    body = <<"hello">>}, <<>>}, Result)
        end
    end, lists:seq(0, byte_size(Data))).

request_line_checked_before_headers_test() ->
    Filler = binary:copy(<<"x">>, 2000),
    ?assertEqual({error, bad_request},
        whitecap_protocol:request(<<"NOT-HTTP\r\nHost: x">>)),
    ?assertEqual({error, bad_request},
        whitecap_protocol:request(<<"NOT-HTTP\r\n", Filler/binary>>)),
    ?assertEqual({error, unsupported_feature},
        whitecap_protocol:request(<<"GET / HTTP/1.0\r\nHost: x\r\nAcc">>)),
    ?assertEqual({error, unsupported_feature},
        whitecap_protocol:request(<<"DELETE / HTTP/1.1\r\n">>)),
    ?assertEqual({error, unsupported_feature},
        whitecap_protocol:request(<<"POST / HTTP/1.0\r\n", Filler/binary>>)).

empty_request_line_test() ->
    ?assertEqual({error, bad_request},
        whitecap_protocol:request(<<"\r\n\r\n">>)),
    ?assertEqual({error, bad_request},
        whitecap_protocol:request(<<"\r\nGET / HTTP/1.1\r\n\r\n">>)).

lowercase_content_length_test() ->
    Post = <<"POST /x HTTP/1.1\r\ncontent-length: 3\r\n\r\nabc">>,
    ?assertMatch({ok, #whitecap_req {state = done, content_length = 3,
        body = <<"abc">>}, <<>>}, whitecap_protocol:request(Post)).

lowercase_chunked_unsupported_test() ->
    Req = <<"POST /x HTTP/1.1\r\ntransfer-encoding: chunked\r\n\r\n">>,
    ?assertEqual({error, unsupported_feature},
        whitecap_protocol:request(Req)).

content_length_lookalike_test() ->
    Post = <<"POST /x HTTP/1.1\r\nContent-Type: text/plain\r\n",
        "Content-Language: en\r\ncontent-type: x\r\nTransfer: a\r\n",
        "transfer-x: b\r\nContent-Length: 3\r\nContent-Length: 9\r\n\r\nabc">>,
    ?assertMatch({ok, #whitecap_req {state = done, content_length = 3,
        body = <<"abc">>}, <<>>}, whitecap_protocol:request(Post)).

bad_request_test() ->
    ?assertEqual({error, bad_request},
        whitecap_protocol:request(<<"NOT-HTTP\r\n\r\n">>)).

http_10_unsupported_test() ->
    ?assertEqual({error, unsupported_feature},
        whitecap_protocol:request(<<"GET / HTTP/1.0\r\n\r\n">>)).

unknown_verb_unsupported_test() ->
    ?assertEqual({error, unsupported_feature},
        whitecap_protocol:request(<<"DELETE / HTTP/1.1\r\n\r\n">>)).

chunked_unsupported_test() ->
    Req = <<"POST /x HTTP/1.1\r\nTransfer-Encoding: chunked\r\n\r\n">>,
    ?assertEqual({error, unsupported_feature},
        whitecap_protocol:request(Req)).

non_integer_content_length_test() ->
    Req = <<"POST /x HTTP/1.1\r\nContent-Length: abc\r\n\r\n">>,
    ?assertEqual({error, bad_request}, whitecap_protocol:request(Req)).

empty_content_length_test() ->
    Req = <<"POST /x HTTP/1.1\r\nContent-Length: \r\n\r\n">>,
    ?assertEqual({error, bad_request}, whitecap_protocol:request(Req)).

negative_content_length_test() ->
    Req = <<"POST /x HTTP/1.1\r\nContent-Length: -5\r\n\r\n">>,
    ?assertEqual({error, bad_request}, whitecap_protocol:request(Req)).

headers_test() ->
    ?assertEqual({ok, [
        {<<"Host">>, <<"127.0.0.1:8080">>},
        {<<"User-Agent">>, <<"curl/7.54.0">>},
        {<<"Content-Length">>, <<"5">>}
    ]}, whitecap_protocol:headers([
        <<"Host: 127.0.0.1:8080">>,
        <<"User-Agent: curl/7.54.0">>,
        <<"Content-Length: 5">>
    ])).

headers_no_colon_test() ->
    ?assertEqual({error, invalid_headers},
        whitecap_protocol:headers([<<"NoColonHere">>])).

headers_no_space_test() ->
    ?assertEqual({error, invalid_headers},
        whitecap_protocol:headers([<<"Host:127.0.0.1">>])).
