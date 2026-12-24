-module(hikyaku_adapter).
-moduledoc """
Behaviour for delivery adapters.

A mailer's `config/0` names the adapter under `adapter`, and
`hikyaku_mailer:deliver/2` passes the whole config map to the adapter's
`deliver/2`. Built-in adapters: `hikyaku_adapter_smtp`,
`hikyaku_adapter_sendgrid`, `hikyaku_adapter_mailgun`, `hikyaku_adapter_ses`,
`hikyaku_adapter_logger` and `hikyaku_adapter_test`.
""".

-include("hikyaku.hrl").

-doc "The mailer's config map, including the `adapter` key.".
-type config() :: map().

-export_type([config/0]).

-doc "Deliver `Email` with `Config`.".
-callback deliver(#hikyaku_email{}, config()) ->
    {ok, term()} | {error, term()}.
