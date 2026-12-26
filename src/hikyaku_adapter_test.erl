-module(hikyaku_adapter_test).
-moduledoc """
Sends each email to a process as `{hikyaku_email, Email}`, for tests.

Config key: `pid` (default the calling process).
""".
-behaviour(hikyaku_adapter).

-include("hikyaku.hrl").

-export([deliver/2]).

-doc """
Send `{hikyaku_email, Email}` to the configured process.

```erlang
1> hikyaku_adapter_test:deliver(hikyaku_email:new(), #{pid => self()}).
{ok,#{status => sent}}
```
""".
-spec deliver(#hikyaku_email{}, map()) -> {ok, #{status := sent}}.
deliver(Email, Config) ->
    Pid = maps:get(pid, Config, self()),
    Pid ! {hikyaku_email, Email},
    {ok, #{status => sent}}.
