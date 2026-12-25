-module(opentelemetry_nova).
-moduledoc """
OpenTelemetry instrumentation for Nova. See the README for the full setup.
""".

-export([setup/0, setup/1]).

-include_lib("opentelemetry_api/include/opentelemetry.hrl").

-doc "Creates the HTTP server metric instruments. Call it once from your application's `start/2`.".
-spec setup() -> ok.
setup() ->
    opentelemetry:get_application_tracer(?MODULE),
    otel_meter:create_histogram(meter(), 'http.server.request.duration', #{
        description => <<"Duration of HTTP server requests">>,
        unit => s,
        advisory_params => #{
            explicit_bucket_boundaries => [
                0.005, 0.01, 0.025, 0.05, 0.075, 0.1, 0.25, 0.5, 0.75, 1.0, 2.5, 5.0, 7.5, 10.0
            ]
        }
    }),
    otel_meter:create_updown_counter(meter(), 'http.server.active_requests', #{
        description => <<"Number of active HTTP server requests">>,
        unit => '{request}'
    }),
    otel_meter:create_histogram(meter(), 'http.server.request.body.size', #{
        description => <<"Size of HTTP server request bodies">>,
        unit => 'By'
    }),
    otel_meter:create_histogram(meter(), 'http.server.response.body.size', #{
        description => <<"Size of HTTP server response bodies">>,
        unit => 'By'
    }),
    ok.

-doc """
Same as `setup/0`. With `#{prometheus => #{port => Port}}` it also starts
`otel_nova_prom_server` linked to the caller. Prefer adding
`otel_nova_prom_server:child_spec/1` to your supervisor instead, so the
listener is stopped with your application.
""".
-spec setup(#{prometheus => map()}) -> ok.
setup(Opts) ->
    setup(),
    case maps:get(prometheus, Opts, undefined) of
        undefined ->
            ok;
        PromOpts when is_map(PromOpts) ->
            {ok, _} = otel_nova_prom_server:start_link(PromOpts),
            ok
    end.

-spec meter() -> otel_meter:t().
meter() ->
    case opentelemetry:get_application_scope(?MODULE) of
        undefined -> opentelemetry_experimental:get_meter();
        Scope -> opentelemetry_experimental:get_meter(Scope)
    end.
