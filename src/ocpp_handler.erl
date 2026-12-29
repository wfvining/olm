-module(ocpp_handler).
-moduledoc """
Gerneric code for an ocpp message/event handler.
""".
%% This is an alternative to the gen_event-based implementation that
%% is intended to be simpler. I am abandoning the multiple handler
%% approach in favor of a single server. If users want multiple
%% handlers can add their own event manager.

-export([start_link/3]).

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
    {ok, ocpp:version(), NewState :: term()} | {error, not_supported, NewState}
when
    NewState :: term().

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

-record(state, {station_id :: binary(), mod :: module(), state :: term()}).

-spec start_link(StationID :: binary(), HandlerModule :: module(), HandlerInitArg :: term()) ->
    gen_server:start_ret().
start_link(StationID, HandlerModule, HandlerInitArg) ->
    gen_server:start_link(
        ?registry(StationID), ?MODULE, {StationID, HandlerModule, HandlerInitArg}, []
    ).

-spec connect(StationID :: binary(), Versions :: [Version]) ->
    {ok, Version} | {errpr, not_supported}
when
    Version :: ocpp:version().
connect(StationID, Versions) ->
    gen_server:call(?registry(StationID), {connect, Versions}).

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

handle_call({connect, Versions}, _From, St = #state{mod = Mod, state = State}) ->
    case Mod:connect(Versions, State) of
        {ok, Version, NewState} ->
            {reply, {ok, Version}, St#state{state = NewState}};
        {error, not_supported, NewState} ->
            {reply, {error, not_supported}, St#state{state = NewState}}
    end.

handle_cast(Request, State) ->
    erlang:error(not_implemented).
