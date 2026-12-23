-module(arizona_capture_backend).
-export([error_template/1]).

%% Only the `arizona_renderer` error callback, echoing what it is handed, so a
%% case can see exactly what `arizona_error_template` passes a backend.

-spec error_template(map()) -> {binary(), binary()}.
error_template(Context) ->
    {~"application/x-erlang", term_to_binary(Context)}.
