-module(arizona_changed).
-moduledoc """
What `arizona_live` hands `arizona_diff:diff/4` as changed, for a suite that diffs without
a live process. Mirrors its private `compute_changed/2`.
""".
-export([between/2]).

-spec between(az:bindings(), az:bindings()) -> #{term() => term()}.
between(Old, New) ->
    Given = #{K => V || K := V <- New, not holds(K, V, Old)},
    Removed = #{K => removed || K := _ <- Old, not is_map_key(K, New)},
    maps:merge(Given, Removed).

holds(K, V, Bindings) ->
    case Bindings of
        #{K := V} -> true;
        #{} -> false
    end.
