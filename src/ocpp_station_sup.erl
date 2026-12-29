-module(ocpp_station_sup).

-behavior(supervisor).

-export([start_link/3]).
-export([init/1]).

-define(registry(Name), {via, gproc, ?name(Name)}).
-define(name(Name), {n, l, {ocpp_station, Name, sup}}).

start_link(StationID, Handler, InitArg) ->
    supervisor:start_link(
        ?registry(StationID),
        ?MODULE,
        {StationID, Handler, InitArg}
    ).

init({StationID, Handler, InitArg}) ->
    SupFlags = #{
        strategy => one_for_one
    },
    ChildSpecs = [
        #{
            id => ocpp_report_sup,
            start => {ocpp_report_sup, start_link, [StationID]},
            type => supervisor
        },
        #{
            id => ocpp_transaction_sup,
            start => {ocpp_transaction_sup, start_link, [StationID]},
            type => supervisor
        },
        #{
            id => ocpp_evse_sup,
            start => {ocpp_evse_sup, start_link, [StationID]},
            type => supervisor
        },
        #{
            id => ocpp_handler,
            start => {ocpp_handler, start_link, [StationID, Handler, InitArg]}
        },
        #{
            id => ocpp_station,
            start => {ocpp_station, start_link, [StationID]}
        }
    ],
    {ok, {SupFlags, ChildSpecs}}.
