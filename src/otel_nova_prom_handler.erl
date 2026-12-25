-module(otel_nova_prom_handler).
-moduledoc """
Cowboy handler that serves the latest `otel_nova_prom_exporter` output.

`otel_nova_prom_server` mounts it on `/metrics`. To serve metrics from a
listener of your own, add it to that listener's Cowboy dispatch rules.
""".

-export([init/2]).

-doc """
Replies `200` with the text from `otel_nova_prom_exporter:get_metrics/0` and
content type `text/plain; version=0.0.4; charset=utf-8`, whatever the
request method or path. The body is empty before the first export.
""".
-spec init(cowboy_req:req(), State) -> {ok, cowboy_req:req(), State}.
init(Req0, State) ->
    Body = otel_nova_prom_exporter:get_metrics(),
    Req = cowboy_req:reply(
        200,
        #{
            <<"content-type">> => <<"text/plain; version=0.0.4; charset=utf-8">>
        },
        Body,
        Req0
    ),
    {ok, Req, State}.
