# OCPP

An OTP application for communication with electric vehicle charging
stations using the Open Charge Point Protocol. The application is
intended as a framework for building a charging station management
system (CSMS).

This is nominally the version 1.0 follow on to the
[original prototype](https://github.com/wfvining/ocpp) I buit several
years ago. There are some substantial improvement over the prototype.
Most obviously, the elimination of the message parsing dependency,
`jerk` (a cute idea that didn't pan out).

## Architecture

The application does not manage any communication directly. Instead,
it assumes a process handling a websocket connection handles all
network communication. This process interacts with the `ocpp`
application by passing raw RPC binaries via `ocpp_station:rpc/2` and
receiving Erlang messages with the form `{ocpp, _}` that provide
RPC messages to be sent along with other relevant information.

### CSMS View

Stations must be known to the application before before a charging
station connects. To accomplish this a CSMS must add the station to
the application via an API function in `ocpp` (not implemented yet).
To add a station a station ID, an `ocpp_handler` implementation,
and an `init` argument for the handler implementation are required.
The handler is the specific code that is used by the generic station
handler to process messages and events coming from the station.

### Station

Each station is modeled as separate supervision tree composed of
five peocesses.

1. Devide Model. A cache of the station device model received via
   reports and `GetVariables` requests.
2. Report Manager. A server responsible for receiving and collecting
   report parts, updating the device model, and issuing notifications
   when reporting is complete.
3. Transaction Supervisor. A supervisor for processes that manage
   ongoing transaction.
4. OCPP Handler. A server that uses an implementation of the
   `ocpp_handler` behavior to process OCPP messages.
5. OCPP Station. The protocol state machine. Responsible for managing
   the connection state and interacting with the external websocket
   connection handler.

## Changes from Version 0.1

### Data-driven Message Parsing and Validation

A data set of message specs exists in the application's `priv` directory.
This contains the descriptions the message fields---types, constraints,
required fields, etc.---along with a set of "overrides" that set defaults
and ranges for message parameters defined by the OCPP standard, but not
in the accompanying JSON schemas.

### Support Multiple OCPP Versions

Still only partially implemented; however, the new architecture is more
amenable to different protocol versions.

### Device Model

The device model can be seeded directly when the station is added
to the application. While the details are not fully fleshed out, this
will make it easier to migrate the station to a different node or to
recover after a failure.

### OCPP 2.0.1 `BootNotification` Semantics

Boot notification semantics were incorrect in the prototype. They
assumed that a boot notification would always follow a
disconnect/reconnect cycle; however, boot notifications are only
sent when a station power cycles. This is now correctly implemented.
