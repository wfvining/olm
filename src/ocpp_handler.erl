-module(ocpp_handler).
-moduledoc """
Gerneric code for an ocpp message/event handler.
""".

-define(registry(Name), {via, gproc, ?name(Name)}).
-define(name(Name), {n, l, {ocpp_station, Name, handler}}).

-type handle_rpccall_ret() ::
    ok
    | auto
    | drop
    | notimplemented
    | notsupported
    | {callerror, ocpp_rpc:callerror()}
    | {error, Details :: #{atom() | binary() | integer() => json:encode_value()}}.

%% Callbacks for `gen_server`
-export([init/1, handle_call/3, handle_cast/2, connect/2, start_link/3, rpccall/3]).

-callback init(StationID :: binary(), InitArg :: term()) -> {ok, term()} | {error, term()}.
-callback connect(Versions :: [ocpp:version()], State :: term()) ->
    {accepted, ocpp:version(), NewState :: term()} | {rejected, NewState} | {error, Reason}
when
    NewState :: term(),
    Reason :: term().

-doc """
Callback responsible for processing the message.

Invoked whenever an RPCCALL message is received. Message processing is
asynchronous. With limited exceptions the response is not returned by
this function. The return value supports some short-circuit
synchronous processing behaviors to enable simpler error handling.
Return values are:

- `ok`: the message has been accepted for processing and will be
  handled asynchronously.
- `auto`: an automatic reply should be generated and returned. This
  produces a meaningful reply for only a small number of message types
  (e.g. `HeartbeatNotification`). For all other types the
  auto-generated reply will most likely be an CALLERROR with code
  `NotSupported`.
- `drop`: drop the message completely; it will not be processed.
- `notimplemented`: automatically generate a CALLERROR with code
  `NotImplemented`.
- `notsupported`: automatically generate a CALLERROR with code
  `NotSupported`.
- `{callerror, CallError}`: respond with the CALLERROR provided.
- `{error, Details}`: an `InternalError` will be sent. `Details` is a
  map that will be encoded in the `ErrorDetails` field of the
  CALLERROR message.
""".
-callback handle_rpccall(
    MessageID :: binary(), Action :: binary(), Payload :: ocpp_message:message()
) -> handle_rpccall_ret().

-record(state, {
    station_id :: binary(),
    mod :: module(),
    connection_monitor :: reference() | undefined,
    state :: term()
}).

-spec start_link(StationID :: binary(), HandlerModule :: module(), HandlerInitArg :: term()) ->
    gen_server:start_ret().
start_link(StationID, HandlerModule, HandlerInitArg) ->
    gen_server:start_link(
        ?registry(StationID), ?MODULE, {StationID, HandlerModule, HandlerInitArg}, []
    ).

-doc """
Attempt to establish a connection from the charging station.

The list of OCPP `Versions` offered by the station is passed to the
handler's callback module for protocol negotiation. If the connection
is accepted the function returns `{accepted, AcceptedVersion}` where
`AcceptedVerion` is a member of `Versions`. If the connection is not
accepted, `rejected` is returned. If an internal error prevents
success (e.g. the callback module raised an excpetion) the return
value is `{error, Reason}`.

If the call succeeds, the handler process monitors the caller. The
handler interprets an exit of the caller as a disconnect and returns
to the disconnected state.
""".
-spec connect(StationID :: binary(), Versions :: [Version]) ->
    {accepted, Version} | rejected | {error, Reason :: term()}
when
    Version :: ocpp:version().
connect(StationID, Versions) ->
    gen_server:call(?registry(StationID), {connect, self(), Versions}).

-doc """
Pass an RPCCALL message to the handler.

Normally the message is handled asynchronously, but a number of return
values fromthis function enable short-circuit, synchronous, processing
for special cases such as errors. The possible return values are the
same as the `c:handle_rpccall/3` callback.
""".
-spec rpccall(StationID :: binary(), MessageID :: binary(), Payload :: ocpp_message:message()) ->
    handle_rpccall_ret().
%% TODO return a ref for the message - or use a ref passed in
rpccall(StationID, MessageID, Payload) ->
    %% TODO not implemented yet
    ok.
%% {ok, make_ref()}.

init({StationID, HandlerModule, InitArg}) ->
    case HandlerModule:init(StationID, InitArg) of
        {ok, State} ->
            {ok, #state{station_id = StationID, mod = HandlerModule, state = State}};
        {error, Reason} ->
            {error, Reason}
    end.

handle_call({connect, _, _}, _From, State = #state{connection_monitor = MonRef}) when
    MonRef =/= undefined
->
    {reply, {error, already_connected}, State};
handle_call({connect, StationPid, Versions}, _From, St = #state{mod = Mod, state = State}) ->
    case Mod:connect(Versions, State) of
        {accepted, Version, NewState} ->
            Ref = monitor(process, StationPid),
            {reply, {accepted, Version}, St#state{state = NewState, connection_monitor = Ref}};
        {rejected, NewState} ->
            {reply, rejected, St#state{state = NewState}};
        {error, Reason, NewState} ->
            {reply, {error, Reason}, St#state{state = NewState}}
    end.

handle_cast(Request, State) ->
    erlang:error(not_implemented).
