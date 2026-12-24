-module(hikyaku_mailer).
-moduledoc """
Behaviour for mailer modules.

A mailer exports `config/0`, which returns the adapter and its settings, and
sends with `deliver/2`:

```erlang
config() ->
    #{adapter => hikyaku_adapter_smtp, relay => <<"smtp.example.com">>}.
```
""".

-include("hikyaku.hrl").

-export([deliver/2]).

-doc "The mailer's config: `adapter` and the settings that adapter reads.".
-callback config() -> map().

-doc """
Validate `Email` and deliver it through the adapter in `Mailer:config()`.

Returns `{error, {validation, Reason}}` without calling the adapter when
there is no sender or no recipient in `To`, `Cc` or `Bcc`; otherwise the
adapter's result.

```erlang
1> hikyaku_mailer:deliver(no_mailer_needed, hikyaku_email:new()).
{error,{validation,<<"from is required">>}}
```
""".
-spec deliver(module(), #hikyaku_email{}) -> {ok, term()} | {error, term()}.
deliver(Mailer, Email = #hikyaku_email{}) ->
    case validate(Email) of
        ok ->
            Config = Mailer:config(),
            #{adapter := Adapter} = Config,
            Adapter:deliver(Email, Config);
        {error, _} = Err ->
            Err
    end.

%%% Internal

validate(#hikyaku_email{from = undefined}) ->
    {error, {validation, <<"from is required">>}};
validate(#hikyaku_email{to = [], cc = [], bcc = []}) ->
    {error, {validation, <<"at least one recipient (to, cc, or bcc) is required">>}};
validate(#hikyaku_email{}) ->
    ok.
