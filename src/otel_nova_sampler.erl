-module(otel_nova_sampler).
-moduledoc """
Sampler that drops server spans for excluded requests, such as health checks
and Prometheus scrapes.

Configure it with a list of `"METHOD /path"` binaries:

```erlang
{opentelemetry, [
    {sampler, {parent_based, #{root => {otel_nova_sampler, [~"GET /metrics", ~"GET /healthz"]}}}}
]}
```

The decision is made when `otel_nova_stream_h` starts the server span, before
Nova has routed the request, so the route template is not known yet. An entry
is compared with the request method and the raw request path (the
`http.request.method` and `url.path` attributes, without the query string),
not with a route template: `~"GET /users/:id"` does not match `/users/42`.
An entry that equals the span name also matches, for server spans started
elsewhere with a final name.

Only server spans are dropped. Wrapped in `parent_based`, it decides for root
spans only; a request with a sampled `traceparent` follows its parent.
""".
-behavior(otel_sampler).

-export([setup/1, description/1, should_sample/7]).

-include_lib("opentelemetry_api/include/opentelemetry.hrl").
-include_lib("opentelemetry/include/otel_sampler.hrl").

-doc """
Sampler setup callback. Takes the list of `"METHOD /path"` binaries to
exclude.
""".
-spec setup([binary()]) -> #{exclude := [binary()]}.
setup(ExcludeList) when is_list(ExcludeList) ->
    #{exclude => ExcludeList}.

-doc "Returns a description listing the excluded entries.".
-spec description(#{exclude := [binary()]}) -> otel_sampler:description().
description(#{exclude := List}) ->
    iolist_to_binary(io_lib:format("Exclude server spans: ~p", [List])).

-doc """
Returns `{?DROP, [], []}` for a server span whose name, or whose
`"METHOD /path"` built from the `http.request.method` and `url.path`
attributes, is in the exclude list, and `{?RECORD_AND_SAMPLE, [], []}` for
every other span.
""".
-spec should_sample(
    otel_ctx:t(),
    opentelemetry:trace_id(),
    otel_links:t(),
    opentelemetry:span_name(),
    opentelemetry:span_kind(),
    opentelemetry:attributes_map(),
    #{exclude := [binary()]}
) -> otel_sampler:sampling_result().
should_sample(_Ctx, _TraceId, _Links, Name, Kind, Attrs, #{exclude := List}) ->
    case Kind =:= ?SPAN_KIND_SERVER andalso excluded(Name, Attrs, List) of
        true -> {?DROP, [], []};
        false -> {?RECORD_AND_SAMPLE, [], []}
    end.

excluded(Name, Attrs, List) ->
    lists:member(Name, List) orelse lists:member(request_name(Attrs), List).

request_name(#{'http.request.method' := Method, 'url.path' := Path}) when
    is_binary(Method), is_binary(Path)
->
    <<Method/binary, " ", Path/binary>>;
request_name(_Attrs) ->
    undefined.
