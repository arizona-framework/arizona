-module(arizona_flash_SUITE).
-include_lib("stdlib/include/assert.hrl").

-export([all/0]).
-export([init_per_suite/1]).
-export([end_per_suite/1]).

-export([cookie_name_is_az_flash/1]).
-export([encode_decode_round_trips/1]).
-export([encode_bakes_a_signed_expiry/1]).
-export([decode_rejects_tampered_signature/1]).
-export([decode_rejects_malformed/1]).
-export([decode_rejects_signed_payload_that_is_no_flash/1]).
-export([key_normalizes_atom/1]).
-export([resp_cookie_sets_when_flash_present/1]).
-export([resp_cookie_clears_when_consumed/1]).
-export([resp_cookie_none_when_idle/1]).
-export([cookie_secure_follows_env/1]).
-export([host_prefix_round_trips_when_secure/1]).
-export([secret_errors_when_unset/1]).

%% Sequential (not parallel): the cases share the `secret_key` application env,
%% and secret_errors_when_unset/1 toggles it.
all() ->
    [
        cookie_name_is_az_flash,
        encode_decode_round_trips,
        encode_bakes_a_signed_expiry,
        decode_rejects_tampered_signature,
        decode_rejects_malformed,
        decode_rejects_signed_payload_that_is_no_flash,
        key_normalizes_atom,
        resp_cookie_sets_when_flash_present,
        resp_cookie_clears_when_consumed,
        resp_cookie_none_when_idle,
        cookie_secure_follows_env,
        host_prefix_round_trips_when_secure,
        secret_errors_when_unset
    ].

init_per_suite(Config) ->
    application:set_env(arizona, secret_key, ~"test-secret-key-0123456789abcdef"),
    Config.

end_per_suite(_Config) ->
    application:unset_env(arizona, secret_key),
    ok.

cookie_name_is_az_flash(Config) when is_list(Config) ->
    ?assertEqual(~"az_flash", arizona_flash:cookie_name()).

encode_decode_round_trips(Config) when is_list(Config) ->
    Flash = #{~"error" => ~"Invalid email or password.", ~"info" => ~"hi"},
    ?assertEqual(Flash, arizona_flash:decode(arizona_flash:encode(Flash))).

encode_bakes_a_signed_expiry(Config) when is_list(Config) ->
    %% The flash cookie value is signed WITH a baked-in expiry (arizona_crypto:sign/2
    %% with a TTL), not a never-expiring raw sign -- defense-in-depth so a client that
    %% ignores Max-Age and replays a kept cookie past its lifetime is rejected. A fresh
    %% value still round-trips; it is a distinct, expiry-stamped envelope, not the raw
    %% signed form. The expiry rejection itself is covered by arizona_crypto_SUITE.
    Flash = #{~"error" => ~"boom"},
    ?assertEqual(Flash, arizona_flash:decode(arizona_flash:encode(Flash))),
    Raw = arizona_crypto:sign(~"arizona.flash", iolist_to_binary(json:encode(Flash))),
    ?assertNotEqual(Raw, arizona_flash:encode(Flash)).

decode_rejects_tampered_signature(Config) when is_list(Config) ->
    Encoded = arizona_flash:encode(#{~"error" => ~"boom"}),
    %% Corrupt the trailing signature byte; the HMAC check must fail closed.
    ?assertEqual(#{}, arizona_flash:decode(<<Encoded/binary, "x">>)).

decode_rejects_malformed(Config) when is_list(Config) ->
    ?assertEqual(#{}, arizona_flash:decode(~"not-a-flash")),
    ?assertEqual(#{}, arizona_flash:decode(~"")).

%% The signature is good, but what it covers is not a flash map.
decode_rejects_signed_payload_that_is_no_flash(Config) when is_list(Config) ->
    Decode = fun(Payload) ->
        arizona_flash:decode(arizona_crypto:sign(~"arizona.flash", Payload, #{ttl => 60}))
    end,
    ?assertEqual(#{~"info" => ~"x"}, Decode(~"{\"info\":\"x\"}")),
    ?assertEqual(#{}, Decode(~"[1,2]")),
    ?assertEqual(#{}, Decode(~"not json")).

key_normalizes_atom(Config) when is_list(Config) ->
    ?assertEqual(~"error", arizona_flash:key(error)),
    ?assertEqual(~"error", arizona_flash:key(~"error")).

resp_cookie_sets_when_flash_present(Config) when is_list(Config) ->
    {Name, Value, Opts} = arizona_flash:resp_cookie(#{~"error" => ~"x"}, false),
    ?assertEqual(~"az_flash", Name),
    ?assertNotEqual(<<>>, Value),
    ?assert(maps:get(max_age, Opts) > 0),
    ?assertEqual(true, maps:get(http_only, Opts)).

resp_cookie_clears_when_consumed(Config) when is_list(Config) ->
    {Name, Value, Opts} = arizona_flash:resp_cookie(#{}, true),
    ?assertEqual(~"az_flash", Name),
    ?assertEqual(<<>>, Value),
    ?assertEqual(0, maps:get(max_age, Opts)).

resp_cookie_none_when_idle(Config) when is_list(Config) ->
    ?assertEqual(none, arizona_flash:resp_cookie(#{}, false)).

cookie_secure_follows_env(Config) when is_list(Config) ->
    %% Defaults to false (a Secure cookie is dropped over plain HTTP); honors
    %% flash_secure when set (apps enable it in production).
    {_, _, Default} = arizona_flash:resp_cookie(#{~"error" => ~"x"}, false),
    ?assertEqual(false, maps:get(secure, Default)),
    application:set_env(arizona, flash_secure, true),
    try
        {_, _, Secure} = arizona_flash:resp_cookie(#{~"error" => ~"x"}, false),
        ?assertEqual(true, maps:get(secure, Secure))
    after
        application:unset_env(arizona, flash_secure)
    end.

host_prefix_round_trips_when_secure(Config) when is_list(Config) ->
    %% With flash_secure enabled the cookie uses the `__Host-` prefixed name
    %% (Secure + Path=/ + Domain-less enforced by the browser), closing
    %% sibling-subdomain cookie tossing -- mirroring session_secure. Write and
    %% read sides must agree on the name.
    application:set_env(arizona, flash_secure, true),
    try
        ?assertEqual(~"__Host-az_flash", arizona_flash:cookie_name()),
        {~"__Host-az_flash", Value, Opts} = arizona_flash:set_cookie(#{~"error" => ~"boom"}),
        ?assertMatch(#{secure := true, path := ~"/"}, Opts),
        ?assertNot(maps:is_key(domain, Opts)),
        ?assertMatch({~"__Host-az_flash", <<>>, _}, arizona_flash:clear_cookie()),
        %% End-to-end through arizona_req: a request carrying the prefixed
        %% cookie consumes the flash.
        Req0 = arizona_req_test_adapter:new(#{cookies => [{~"__Host-az_flash", Value}]}),
        {Flash, _Req1} = arizona_req:consume_flash(Req0),
        ?assertEqual(#{~"error" => ~"boom"}, Flash)
    after
        application:unset_env(arizona, flash_secure)
    end,
    %% secure=false keeps the plain name.
    ?assertEqual(~"az_flash", arizona_flash:cookie_name()).

secret_errors_when_unset(Config) when is_list(Config) ->
    application:unset_env(arizona, secret_key),
    try
        ?assertError(secret_key_not_configured, arizona_flash:secret())
    after
        application:set_env(arizona, secret_key, ~"test-secret-key-0123456789abcdef")
    end.
