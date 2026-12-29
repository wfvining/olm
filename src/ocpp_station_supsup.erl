-module(ocpp_station_supsup).

-behaviour(supervisor).

-export([start_link/0, add_station/3]).
-export([init/1]).

-define(SERVER, ?MODULE).

start_link() ->
    supervisor:start_link({local, ?SERVER}, ?MODULE, []).

-spec add_station(StationID :: binary(), HandlerMod :: module(), HandlerInitArg :: term()) ->
    supervisor:startchild_ret().
add_station(StationID, HandlerMod, HandlerInitArg) ->
    supervisor:start_child(?SERVER, [StationID, HandlerMod, HandlerInitArg]).

init([]) ->
    SupFlags = #{
        strategy => simple_one_for_one,
        intensity => 1,
        period => 1
    },
    ChildSpec = #{
        id => ocpp_station_sup,
        start => {ocpp_station_sup, start_link, []},
        type => supervisor
    },
    {ok, {SupFlags, [ChildSpec]}}.
