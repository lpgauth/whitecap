-module(whitecap_protocol).
-include("whitecap.hrl").

-compile(inline).
-compile({inline_size, 512}).

-export([
    bin_patterns/0,
    headers/1,
    request/1,
    request/2,
    request/3
]).

-record(bin_patterns, {
    rn :: binary:cp()
}).

-type bin_patterns() :: #bin_patterns {}.
-type error()        :: {error, reason()}.
-type reason()       :: bad_request | not_enough_data | unsupported_feature.

-export_type([bin_patterns/0]).

%% public
-spec bin_patterns() ->
    bin_patterns().

bin_patterns() ->
    #bin_patterns {
        rn = binary:compile_pattern(<<"\r\n">>)
    }.

-spec headers([binary()]) ->
    {ok, [{binary(), undefined | binary()}]} | {error, invalid_headers}.

headers(Headers) ->
    parse_headers(Headers, []).

-spec request(binary()) ->
    {ok, whitecap_req(), binary()} | error().

request(Data) ->
    request(Data, bin_patterns()).

-spec request(binary(), bin_patterns()) ->
    {ok, whitecap_req(), binary()} | error().

request(Data, BinPatterns) ->
    request(Data, undefined, BinPatterns).

-spec request(binary(), undefined | whitecap_req(), bin_patterns()) ->
    {ok, whitecap_req(), binary()} | error().

request(Data, undefined, #bin_patterns {rn = Rn}) ->
    split_lines(Data, Rn, first_window(Data), []);
request(Data, #whitecap_req {
        state = body,
        content_length = ContentLength
    } = Request, _BinPatterns) when byte_size(Data) >= ContentLength ->

    <<Body:ContentLength/binary, Rest/binary>> = Data,

    {ok, Request#whitecap_req {
        state = done,
        body = Body
    }, Rest};
request(Data, #whitecap_req {
        state = body
    } = Req, _BinPatterns) ->

    {ok, Req, Data}.

%% private
build_request(Verb, Path, Headers, Rest) ->
    case content_length(Headers) of
        {error, Reason} ->
            {error, Reason};
        Length when Length =:= undefined; Length =:= 0 ->
            {ok, new_request(done, Verb, Path, Headers, Length, undefined),
                Rest};
        Length when byte_size(Rest) =:= Length ->
            {ok, new_request(done, Verb, Path, Headers, Length, Rest), <<>>};
        Length when byte_size(Rest) > Length ->
            <<Body:Length/binary, Rest2/binary>> = Rest,
            {ok, new_request(done, Verb, Path, Headers, Length, Body), Rest2};
        Length ->
            {ok, new_request(body, Verb, Path, Headers, Length, undefined),
                Rest}
    end.

%% The last element is the data after the last CRLF that the split
%% found. Thus a line is complete only if a subsequent element follows
%% it. A window with no CRLF contains a line that is longer than the
%% window.
collect_lines([Line, Rest], _Data, _Offset, _Rn, _Window, Acc)
        when byte_size(Line) =:= 0 ->
    parse_head(Acc, Rest);
collect_lines([Line, _ | _], Data, Offset, _Rn, _Window, Acc)
        when byte_size(Line) =:= 0 ->
    <<_:(Offset + 2)/binary, Rest/binary>> = Data,
    parse_head(Acc, Rest);
collect_lines([Line | [_ | _] = T], Data, Offset, Rn, Window, Acc) ->
    Offset2 = Offset + byte_size(Line) + 2,
    collect_lines(T, Data, Offset2, Rn, Window, [Line | Acc]);
collect_lines([_], Data, _Offset, _Rn, Window, Acc)
        when byte_size(Data) =< Window ->
    incomplete(Acc);
collect_lines([_], Data, 0, Rn, Window, Acc) ->
    case binary:split(Data, Rn) of
        [Line, Rest] ->
            split_lines(Rest, Rn, next_window(Window), [Line | Acc]);
        [_] ->
            incomplete(Acc)
    end;
collect_lines([Tail], _Data, _Offset, Rn, Window, Acc) ->
    split_lines(Tail, Rn, next_window(Window), Acc).

%% The compiler compares a literal of 8 bytes or less inline. A longer
%% literal causes a function call for each header that does not match.
content_length([]) ->
    undefined;
content_length([<<"Content-", Rest/binary>> | T]) ->
    case Rest of
        <<"Length: ", Value/binary>> ->
            parse_content_length(Value);
        _ ->
            content_length(T)
    end;
content_length([<<"content-", Rest/binary>> | T]) ->
    case Rest of
        <<"length: ", Value/binary>> ->
            parse_content_length(Value);
        _ ->
            content_length(T)
    end;
content_length([<<"Transfer", Rest/binary>> | T]) ->
    case Rest of
        <<"-Encoding: chunked">> ->
            {error, unsupported_feature};
        _ ->
            content_length(T)
    end;
content_length([<<"transfer", Rest/binary>> | T]) ->
    case Rest of
        <<"-encoding: chunked">> ->
            {error, unsupported_feature};
        _ ->
            content_length(T)
    end;
content_length([_ | T]) ->
    content_length(T).

%% The body follows a POST or a PUT, and CRLF is rare in a body. Thus
%% one large window usually contains the full head. For the other
%% verbs, a pipelined request can follow. A large window also splits
%% that request, and the result is not used.
first_window(<<"P", _/binary>>) -> 512;
first_window(_) -> 64.

%% An incorrect request line gives an error immediately. The server
%% does not wait for the remaining headers.
incomplete([]) ->
    {error, not_enough_data};
incomplete(Acc) ->
    case parse_status_line(lists:last(Acc)) of
        {error, Reason} ->
            {error, Reason};
        _ ->
            {error, not_enough_data}
    end.

next_window(64) -> 256;
next_window(_) -> 1024.

parse_content_length(Bin) ->
    try binary_to_integer(Bin) of
        N when N >= 0 ->
            N;
        _ ->
            {error, bad_request}
    catch
        error:badarg ->
            {error, bad_request}
    end.

parse_head(Acc, Rest) ->
    case lists:reverse(Acc) of
        [Line | Headers] ->
            case parse_status_line(Line) of
                {error, Reason} ->
                    {error, Reason};
                {Verb, Path} ->
                    build_request(Verb, Path, Headers, Rest)
            end;
        [] ->
            {error, bad_request}
    end.

parse_headers([], Acc) ->
    {ok, lists:reverse(Acc)};
parse_headers([Header | T], Acc) ->
    case binary:split(Header, <<":">>) of
        [Header] ->
            {error, invalid_headers};
        [Key, <<>>] ->
            parse_headers(T, [{Key, undefined} | Acc]);
        [Key, <<" ", Value/binary>>] ->
            parse_headers(T, [{Key, Value} | Acc]);
        [_Key, _Value] ->
            {error, invalid_headers}
    end.

parse_status_line(Line) ->
    Size = byte_size(Line),
    case Line of
        <<"POST ", Path:(Size - 14)/binary, " HTTP/1.1">> ->
            {post, Path};
        <<"GET ", Path:(Size - 13)/binary, " HTTP/1.1">> ->
            {get, Path};
        <<"PUT ", Path:(Size - 13)/binary, " HTTP/1.1">> ->
            {put, Path};
        <<"HEAD ", Path:(Size - 14)/binary, " HTTP/1.1">> ->
            {head, Path};
        <<_:(Size - 9)/binary, " HTTP/1.1">> ->
            {error, unsupported_feature};
        <<_:(Size - 9)/binary, " HTTP/1.0">> ->
            {error, unsupported_feature};
        _ ->
            {error, bad_request}
    end.

new_request(State, Verb, Path, Headers, ContentLength, Body) ->
    #whitecap_req {
        state = State,
        verb = Verb,
        path = Path,
        headers = Headers,
        content_length = ContentLength,
        body = Body
    }.

%% One global split for each window is faster than one split for each
%% line. The window is small at first and then increases. Thus the
%% parser splits only a small quantity of data after the blank line.
split_lines(Data, Rn, Window, Acc) ->
    Lines = case byte_size(Data) > Window of
        true ->
            binary:split(Data, Rn, window_opts(Window));
        false ->
            binary:split(Data, Rn, [global])
    end,
    collect_lines(Lines, Data, 0, Rn, Window, Acc).

%% These are literals. Thus a call does not build an option list.
window_opts(64) -> [global, {scope, {0, 64}}];
window_opts(256) -> [global, {scope, {0, 256}}];
window_opts(512) -> [global, {scope, {0, 512}}];
window_opts(1024) -> [global, {scope, {0, 1024}}].
