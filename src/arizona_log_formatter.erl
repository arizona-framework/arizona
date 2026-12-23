-module(arizona_log_formatter).
-moduledoc """
A `logger` formatter that prints a request's ID.

Arizona puts the request's ID (`arizona_req:request_id/1`) in the logger metadata of
the process serving it, so every log line of the request carries it as
`request_id`, a crash report Arizona does not write (a live process's) included.
OTP's `logger_formatter` prints a binary metadata value as an Erlang term
(`<<"abc">>`), so this formatter hands it over as text, then delegates to
`logger_formatter` with the same config. Arizona's own crash lines already carry
the ID in their text (`request_id=<Id> ...`, readable with any formatter) and are
flagged so, so this formatter leaves the ID out of them rather than print it
twice.

Set it as a text handler's formatter, with a template that names `request_id`:

```erlang
{kernel, [
    {logger, [
        {handler, default, logger_std_h, #{
            formatter => {arizona_log_formatter, #{
                template => [
                    time, " ", level, ": ",
                    {request_id, ["request_id=", request_id, " "], []},
                    msg, "\\n"
                ]
            }}
        }}
    ]}
]}.
```

Only the formatter is set, so the handler keeps its default filters. A
structured (JSON) formatter reads `request_id` from the metadata itself and does
not need this one.
""".

-behaviour(logger_formatter).

%% --------------------------------------------------------------------
%% API function exports
%% --------------------------------------------------------------------

-export([format/2]).
-export([check_config/1]).

%% --------------------------------------------------------------------
%% Ignore xref warnings
%% --------------------------------------------------------------------

%% Called by `logger` through a handler's `formatter`, not directly.
-ignore_xref([format/2]).
-ignore_xref([check_config/1]).

%% --------------------------------------------------------------------
%% API Functions
%% --------------------------------------------------------------------

-doc """
Formats `LogEvent` with `logger_formatter`, the request ID turned to text.
""".
-spec format(LogEvent, Config) -> unicode:chardata() when
    LogEvent :: logger:log_event(),
    Config :: logger:formatter_config().
format(#{meta := Meta} = LogEvent, Config) ->
    logger_formatter:format(LogEvent#{meta => request_id_as_text(Meta)}, Config).

-doc "Checks `Config` as `logger_formatter` does.".
-spec check_config(Config) -> ok | {error, term()} when
    Config :: logger:formatter_config().
check_config(Config) ->
    logger_formatter:check_config(Config).

%% --------------------------------------------------------------------
%% Internal functions
%% --------------------------------------------------------------------

request_id_as_text(#{request_id_in_text := true} = Meta) ->
    maps:remove(request_id, Meta);
request_id_as_text(#{request_id := Id} = Meta) when is_binary(Id) ->
    Meta#{request_id => binary_to_list(Id)};
request_id_as_text(Meta) ->
    Meta.
