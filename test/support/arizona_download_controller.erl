-module(arizona_download_controller).
-moduledoc """
**TEST FIXTURE.** A small CSV sent as an attachment, so navigating to it downloads a
file and leaves the page where it is.
""".

-export([handle/2]).

-spec handle(Req, Ctx) -> {Reply, Req} when
    Req :: arizona_req:request(),
    Ctx :: arizona_controller:context(),
    Reply :: arizona_controller:reply().
handle(Req, _Ctx) ->
    Headers = [
        {~"content-type", ~"text/csv"},
        {~"content-disposition", ~"attachment; filename=\"export.csv\""}
    ],
    {{200, Headers, ~"a,b\n1,2\n"}, Req}.
