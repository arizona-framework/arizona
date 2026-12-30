-module(arizona_large_controller).
-moduledoc """
**TEST FIXTURE.** Answers and takes bodies far larger than the flow-control windows of
HTTP/2 and HTTP/3, so a window that isn't given back stops them. `x-sha256` is the hash
of what a browser has to end up with.
""".

-export([init/0]).
-export([handle/2]).

%% More than the 15 MB Chromium lets a connection have on the way.
-define(NUMBERS, 5_000_000).
-define(CHUNK, 100_000).

%% Kept, as building it takes longer than sending it.
-spec init() -> ok.
init() ->
    Body = <<<<N:32>> || N <- lists:seq(1, ?NUMBERS)>>,
    File = filename:join(filename:dirname(code:which(?MODULE)), "arizona_large.bin"),
    ok = file:write_file(File, Body),
    persistent_term:put(?MODULE, #{body => Body, file => File, sha256 => sha256(Body)}).

-spec handle(Req, Ctx) -> {Reply, Req} when
    Req :: arizona_req:request(),
    Ctx :: arizona_controller:context(),
    Reply :: arizona_controller:reply().
handle(Req0, #{state := upload}) ->
    {ok, Body, Req} = arizona_req:body(Req0),
    {{200, [{~"content-type", ~"text/plain"}], sha256(Body)}, Req};
handle(Req, #{state := Way}) ->
    #{body := Body, file := File, sha256 := Sha256} = persistent_term:get(?MODULE),
    Headers = [{~"content-type", ~"application/octet-stream"}, {~"x-sha256", Sha256}],
    Reply =
        case Way of
            buffered ->
                {200, Headers, Body};
            stream ->
                {stream, 200, Headers, fun(Send) -> send_chunks(Body, Send) end};
            sendfile ->
                Size = byte_size(Body),
                Length = {~"content-length", integer_to_binary(Size)},
                {sendfile, 200, [Length | Headers], {File, 0, Size}};
            attachment ->
                Disposition = ~"attachment; filename=\"large.bin\"",
                {200, [{~"content-disposition", Disposition} | Headers], Body}
        end,
    {Reply, Req}.

send_chunks(<<Chunk:?CHUNK/binary, Rest/binary>>, Send) when Rest =/= <<>> ->
    _ = Send(Chunk, nofin),
    send_chunks(Rest, Send);
send_chunks(Last, Send) ->
    Send(Last, fin).

sha256(Body) ->
    binary:encode_hex(crypto:hash(sha256, Body), lowercase).
