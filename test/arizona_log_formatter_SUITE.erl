-module(arizona_log_formatter_SUITE).
-moduledoc false.
-include_lib("stdlib/include/assert.hrl").

-export([all/0]).

-export([prints_the_request_id_as_text/1]).
-export([leaves_it_out_of_a_line_that_holds_it/1]).
-export([leaves_an_event_without_one_alone/1]).
-export([checks_config_as_logger_formatter/1]).
-export([set_as_formatter_keeps_the_handler_filters/1]).

-define(TEMPLATE, [{request_id, ["request_id=", request_id, " "], []}, msg]).

all() ->
    [
        prints_the_request_id_as_text,
        leaves_it_out_of_a_line_that_holds_it,
        leaves_an_event_without_one_alone,
        checks_config_as_logger_formatter,
        set_as_formatter_keeps_the_handler_filters
    ].

%% `logger_formatter` prints a binary metadata value as a term; the request ID
%% comes out as the text the user was shown.
prints_the_request_id_as_text(Config) when is_list(Config) ->
    ?assertEqual(~"request_id=abc123 hello", format(~"hello", #{request_id => ~"abc123"})),
    ?assertEqual(
        ~"request_id=<<\"abc123\">> hello",
        iolist_to_binary(
            logger_formatter:format(event(~"hello", #{request_id => ~"abc123"}), config())
        )
    ).

%% Arizona's own crash lines carry the ID in their text, flagged so: printed once.
leaves_it_out_of_a_line_that_holds_it(Config) when is_list(Config) ->
    ?assertEqual(
        ~"request_id=abc123 boom",
        format(~"request_id=abc123 boom", #{request_id => ~"abc123", request_id_in_text => true})
    ).

leaves_an_event_without_one_alone(Config) when is_list(Config) ->
    ?assertEqual(~"plain", format(~"plain", #{})),
    ?assertEqual(~"request_id=x y", format(~"y", #{request_id => "x"})).

checks_config_as_logger_formatter(Config) when is_list(Config) ->
    ?assertEqual(ok, arizona_log_formatter:check_config(config())),
    ?assertEqual(ok, arizona_log_formatter:check_config(#{chars_limit => 10, single_line => true})).

%% Only the formatter changes, so a handler keeps its filters: a filter instead
%% would decide `log` and print foreign-domain events the defaults drop.
set_as_formatter_keeps_the_handler_filters(Config) when is_list(Config) ->
    {ok, #{filters := Filters, filter_default := Default}} = logger:get_handler_config(default),
    {ok, #{formatter := Formatter}} = logger:get_handler_config(default),
    ok = logger:set_handler_config(default, formatter, {arizona_log_formatter, config()}),
    try
        ?assertMatch(
            {ok, #{
                filters := Filters,
                filter_default := Default,
                formatter := {arizona_log_formatter, _}
            }},
            logger:get_handler_config(default)
        )
    after
        ok = logger:set_handler_config(default, formatter, Formatter)
    end.

format(Msg, Meta) ->
    iolist_to_binary(arizona_log_formatter:format(event(Msg, Meta), config())).

event(Msg, Meta) ->
    #{level => error, msg => {string, Msg}, meta => Meta#{time => logger:timestamp()}}.

config() ->
    #{template => ?TEMPLATE}.
