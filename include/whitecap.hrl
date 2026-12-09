%% records
-record(whitecap_req, {
    state          :: body | done,
    verb           :: verb(),
    path           :: binary(),
    headers        :: [binary()],
    content_length :: undefined | non_neg_integer(),
    body           :: undefined | binary(),
    received       :: undefined | integer()
}).

-type verb()         :: get | head | post | put.
-type whitecap_req() :: #whitecap_req {}.
