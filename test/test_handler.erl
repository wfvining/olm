-module(test_handler).

-include_lib("eunit/include/eunit.hrl").

%%% 0. Set up gproc as a dependency of all fixtures

start_gproc() ->
    application:ensure_all_started(gproc).

teardown_gproc({ok, Apps}) ->
    [application:stop(App) || App <- Apps].

handler_test_() ->
    {setup, fun start_gproc/0, fun teardown_gproc/1, [
        {generator, fun initialize/0},
        {generator, fun connect/0}
        %% fun handle_call/0,
        %% fun handle_callresult/0
    ]}.

mock_handler_init(HandlerMod) ->
    ok = meck:new(HandlerMod, [non_strict]),
    ok = meck:expect(HandlerMod, init, fun(StationID, Arg) ->
        {ok, {state, StationID, Arg}}
    end).

%%% 1. Initialization

initialize() ->
    [{generator, fun start_handler_server/0}].

start_handler_server() ->
    StationID = atom_to_binary(?FUNCTION_NAME, utf8),
    HandlerMod = binary_to_atom(<<StationID/binary, "_handler">>),
    {setup,
        fun() ->
            meck:new(HandlerMod, [non_strict]),
            HandlerMod
        end,
        fun meck:unload/1, fun(_) ->
            {"ocpp_handler can be started and the handler is initialized", fun() ->
                ok = meck:expect(
                    HandlerMod,
                    init,
                    fun(Sid, foo) when Sid =:= StationID ->
                        {ok, {state, Sid, foo}}
                    end
                ),
                {ok, Pid} = ocpp_handler:start_link(StationID, HandlerMod, foo),
                ?assert(meck:called(HandlerMod, init, [StationID, foo])),
                ?assert(meck:validate(HandlerMod))
            end}
        end}.

%%% 2. Connections

connect() ->
    [
        {generator, fun connect_failure/0},
        {generator, fun connect_success/0}
    ].

connect_success() ->
    {foreachx,
        fun(StationID) ->
            HandlerMod = binary_to_atom(<<StationID/binary, "_handler">>),
            meck:new(HandlerMod, [non_strict]),
            HandlerMod
        end,
        fun(_, HandlerMod) ->
            meck:unload(HandlerMod)
        end,
        [
            {~"connect_success", fun connect_success/2},
            {~"connect_success_again", fun connect_success_again/2},
            {~"connect_success_after_failure", fun connect_success_after_failure/2}
        ]}.

-define(handler_fixture(StationID, HandlerMod, InitArg, Tests),
    {setup, local,
        fun() ->
            {ok, Pid} = ocpp_handler:start_link((StationID), (HandlerMod), (InitArg)),
            Pid
        end,
        fun gen_server:stop/1, (Tests)}
).

connect_success(StationID, HandlerMod) ->
    ok = meck:expect(
        HandlerMod,
        init,
        fun(Sid, foo) when Sid =:= StationID ->
            {ok, {state, StationID, foo}}
        end
    ),
    ok = meck:expect(
        HandlerMod,
        connect,
        fun(Versions, {state, Sid, foo}) when Sid =:= StationID ->
            {accepted, hd(Versions), {state, Sid, bar}}
        end
    ),
    [
        ?handler_fixture(
            StationID,
            HandlerMod,
            foo,
            {"can connect succesfully if Handler:connect/2 returns {accepted, Version, _NewState}",
                fun() ->
                    {accepted, '2.0.1'} = ocpp_handler:connect(StationID, ['2.0.1']),
                    ?assert(meck:called(HandlerMod, connect, [['2.0.1'], {state, StationID, foo}])),
                    ?assert(meck:validate(HandlerMod))
                end}
        )
    ].

connect_success_again(StationID, HandlerMod) ->
    ok = meck:expect(
        HandlerMod,
        init,
        fun(Sid, foo) when Sid =:= StationID ->
            {ok, {state, StationID, foo}}
        end
    ),
    ok = meck:expect(
        HandlerMod,
        connect,
        fun
            (['2.0.1', '2.1'], {state, Sid, foo}) when Sid =:= StationID ->
                {accepted, '2.0.1', {state, Sid, bar}};
            (['2.1'], {state, Sid, bar}) when Sid =:= StationID ->
                {accepted, '2.1', {state, Sid, biz}}
        end
    ),
    ?handler_fixture(
        StationID,
        HandlerMod,
        foo,
        {"connection attempt after accepted connection is rejected", fun() ->
            {accepted, '2.0.1'} = ocpp_handler:connect(StationID, ['2.0.1', '2.1']),
            ?assertEqual({error, already_connected}, ocpp_handler:connect(StationID, ['2.1'])),
            ?assert(meck:called(HandlerMod, connect, [['2.0.1', '2.1'], {state, StationID, foo}])),
            ?assertNot(meck:called(HandlerMod, connect, [['2.1'], {state, StationID, bar}])),
            ?assert(meck:validate(HandlerMod))
        end}
    ).

connect_success_after_failure(StationID, HandlerMod) ->
    ok = meck:expect(
        HandlerMod,
        init,
        fun(Sid, foo) when Sid =:= StationID ->
            {ok, {state, StationID, foo}}
        end
    ),
    ok = meck:expect(
        HandlerMod,
        connect,
        fun
            (['2.0.1', '2.1'], {state, Sid, bar}) when Sid =:= StationID ->
                {accepted, '2.0.1', {state, Sid, biz}};
            (['2.1'], {state, Sid, foo} = State) when Sid =:= StationID ->
                {rejected, {state, Sid, bar}}
        end
    ),
    ?handler_fixture(
        StationID,
        HandlerMod,
        foo,
        {"can connect succesfully after failed attempt", fun() ->
            rejected = ocpp_handler:connect(StationID, ['2.1']),
            {accepted, '2.0.1'} = ocpp_handler:connect(StationID, ['2.0.1', '2.1']),
            ?assert(meck:called(HandlerMod, connect, [['2.0.1', '2.1'], {state, StationID, bar}])),
            ?assert(meck:called(HandlerMod, connect, [['2.1'], {state, StationID, foo}])),
            ?assert(meck:validate(HandlerMod))
        end}
    ).

connect_failure() ->
    %% unsupported version
    %% handler error (e.g. exit)
    [].
