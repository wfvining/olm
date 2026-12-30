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
            %% Add a default expectation for HandlerMod:init/2.
            %% This can be replaced, as needed, in individual
            %% tests
            ok = meck:expect(
                HandlerMod,
                init,
                fun(Sid, _) when Sid =:= StationID ->
                    {ok, undefined}
                end
            ),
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
        {generator, fun disconnect/0},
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

disconnect() ->
    {foreachx,
        fun(DisconnectType) ->
            HandlerMod = list_to_atom(
                "disconnect_" ++ atom_to_list(DisconnectType) ++ "_handler"
            ),
            StationID = list_to_binary(
                "disconnect_" ++ atom_to_list(DisconnectType)
            ),
            ok = meck:new(HandlerMod, [no_link, non_strict]),
            meck:expect(HandlerMod, init, fun(_, _) -> {ok, undefined} end),
            meck:expect(HandlerMod, connect, fun
                (['2.1' | Versions], State) -> {rejected, State};
                (Versions, State) -> {accepted, hd(Versions), State}
            end),
            meck:expect(HandlerMod, disconnect, fun(State) -> {ok, State} end),
            {ok, HandlerPid} = ocpp_handler:start_link(StationID, HandlerMod, undefined),
            {StationID, HandlerMod, HandlerPid}
        end,
        fun(_, {_StationID, HandlerMod, HandlerPid}) ->
            gen_server:stop(HandlerPid),
            meck:unload(HandlerMod)
        end,
        [
            {DisconnectType, fun reconnect_success/2}
         || DisconnectType <- [disconnect_api, handler_exit_normal, handler_exit_abnormal]
        ] ++
            [
                {old_connection_dies, fun old_connection_dies/2},
                {not_connected_disconnect, fun not_connected_disconnect/2}
            ]}.

not_connected_disconnect(_, {StationID, HandlerMod, _}) ->
    F = fun() ->
        {accepted, '2.0.1'} = ocpp_handler:connect(StationID, ['2.0.1']),
        receive
            disconnect_api ->
                ocpp_handler:disconnect(StationID),
                receive
                    exit_normal -> ok
                end;
            handler_exit_normal ->
                ok
        end
    end,
    {
        "Disconnect from process other than the connected process is ignored.",
        fun() ->
            ConnPid = spawn(F),
            timer:sleep(10),
            ok = ocpp_handler:disconnect(StationID),
            ?assertEqual(0, meck:num_calls(HandlerMod, disconnect, ['_'])),
            ?assertEqual({error, already_connected}, ocpp_handler:connect(StationID, ['2.0.1'])),
            ConnPid ! handler_exit_normal
        end
    }.

old_connection_dies(_, {StationID, HandlerMod, _}) ->
    F = fun() ->
        {accepted, '2.0.1'} = ocpp_handler:connect(StationID, ['2.0.1']),
        receive
            disconnect_api ->
                ocpp_handler:disconnect(StationID),
                receive
                    exit_normal -> ok
                end;
            handler_exit_normal ->
                ok
        end
    end,
    {inorder, [
        {setup, fun() -> meck:reset(HandlerMod) end,
            {
                "When previous connection process dies the handler is not invoked before new connection",
                fun() ->
                    ConnPid1 = spawn_link(F),
                    ConnPid1 ! disconnect_api,
                    timer:sleep(10),
                    unlink(ConnPid1),
                    exit(ConnPid1, killed),
                    timer:sleep(20),
                    ?assertEqual(1, meck:num_calls(HandlerMod, disconnect, ['_']))
                end
            }},
        {setup, fun() -> meck:reset(HandlerMod) end,
            {"When previous connection process dies the handler is not invoked with new connection",
                fun() ->
                    ConnPid = spawn_link(F),
                    ConnPid ! disconnect_api,
                    timer:sleep(10),
                    ConnPid1 = spawn_link(F),
                    timer:sleep(10),
                    unlink(ConnPid),
                    exit(ConnPid, killed),
                    timer:sleep(20),
                    ?assertEqual(1, meck:num_calls(HandlerMod, disconnect, ['_'])),
                    ?assertEqual(
                        {error, already_connected}, ocpp_handler:connect(StationID, ['2.0.1'])
                    ),
                    unlink(ConnPid1),
                    ConnPid1 ! handler_exit_normal,
                    timer:sleep(20),
                    ?assertEqual({accepted, '2.0.1'}, ocpp_handler:connect(StationID, ['2.0.1']))
                end}}
    ]}.

reconnect_success(DisconnectType, {StationID, HandlerMod, _}) ->
    F = fun() ->
        {accepted, '2.0.1'} = ocpp_handler:connect(StationID, ['2.0.1']),
        receive
            disconnect_api ->
                ocpp_handler:disconnect(StationID),
                receive
                    exit_normal -> ok
                end;
            handler_exit_normal ->
                ok;
            handler_exit_abnormal ->
                exit(abnormal)
        end
    end,
    {
        "It is possible to connect again after connected client disconnects [" ++
            atom_to_list(DisconnectType) ++ "]",
        fun() ->
            ConnPid = spawn(F),
            timer:sleep(10),
            ?assertEqual(
                {error, already_connected}, ocpp_handler:connect(StationID, ['2.0.1'])
            ),
            if
                DisconnectType == disconnect_api ->
                    link(ConnPid);
                true ->
                    ok
            end,
            ?assert(is_process_alive(ConnPid)),
            ConnPid ! DisconnectType,
            timer:sleep(10),
            if
                DisconnectType /= disconnect_api ->
                    ?assertNot(is_process_alive(ConnPid));
                true ->
                    ?assert(is_process_alive(ConnPid))
            end,
            ?assertEqual(rejected, ocpp_handler:connect(StationID, ['2.1'])),
            ?assertEqual({accepted, '2.0.1'}, ocpp_handler:connect(StationID, ['2.0.1'])),
            ?assertEqual(
                {error, already_connected}, ocpp_handler:connect(StationID, ['2.1'])
            ),
            ?assert(meck:called(HandlerMod, disconnect, '_')),
            ?assert(meck:validate(HandlerMod)),
            case is_process_alive(ConnPid) of
                true when DisconnectType =:= disconnect_api ->
                    unlink(ConnPid),
                    ConnPid ! exit_normal;
                false ->
                    ok
            end
        end
    }.

connect_failure() ->
    %% unsupported version
    %% handler error (e.g. exit)
    [].
