-module(arizona_untargeted_crash).
-export([mount/1]).
-export([render/1]).

%% A view the parse transform never saw, so it records no render backend
%% (`-arizona_targets`): its crash cannot be answered in a backend.

-spec mount(map()) -> no_return().
mount(_Bindings) ->
    error(untargeted_crash_on_mount).

-spec render(map()) -> no_return().
render(_Bindings) ->
    error(never_rendered).
