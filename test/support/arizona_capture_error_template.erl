-module(arizona_capture_error_template).
-export([render/1]).
-export([crash/1]).
-export([answer/1]).

%% A listener error template for the suites: `render/1` keeps what it is handed
%% in the caller's process dictionary (the HTTP render runs in the test process)
%% and answers plain text; `crash/1` crashes; `answer/1` returns whatever the
%% route's `answer` binding holds, to exercise the return check.

-spec render(map()) -> {binary(), binary()}.
render(Bindings) ->
    _ = put(?MODULE, Bindings),
    {~"text/plain; charset=utf-8", ~"captured"}.

-spec crash(map()) -> no_return().
crash(_Bindings) ->
    erlang:error(template_broke).

-spec answer(map()) -> term().
answer(#{answer := Answer}) ->
    Answer.
