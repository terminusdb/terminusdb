:- module(json_log, [
              json_log_error/1,
              json_log_error/3,
              json_log_error_formatted/2,
              json_log_warning/1,
              json_log_warning/3,
              json_log_warning_formatted/2,
              json_log_notice/1,
              json_log_notice/3,
              json_log_notice_formatted/2,
              json_log_info/1,
              json_log_info/3,
              json_log_info_formatted/2,
              json_log_debug/1,
              json_log_debug/3,
              json_log_debug_formatted/2,
              error_log_enabled/0,
              warning_log_enabled/0,
              notice_log_enabled/0,
              info_log_enabled/0,
              debug_log_enabled/0,
              generate_request_id/2,
              saved_request/5,
              log_http_warning/3
          ]).

:- use_module(config(terminus_config), [log_format/1,
                                        log_level/1,
                                        server_name/1]).
:- use_module(utils).
:- use_module(library(uuid)).
:- use_module(library(apply)).
:- use_module(library(yall)).
:- use_module(library(json)).
:- use_module(library(http/http_stream)).

json_log_raw_text_error(E, Dict) :-
    % oh no! something went wrong while writing a log entry!
    % This is usually a programming error, where a variable is fed
    % into the json writer. We'll log an error here in a known good
    % format.

    term_string(Dict, Dict_String),
    term_string(E, E_String),

    format(user_error, "[ERROR] Error while trying to write a log entry: ~w (~w)~n", [E_String, Dict_String]).


json_log_raw_error(E, Dict) :-
    % oh no! something went wrong while writing a log entry!
    % This is usually a programming error, where a variable is fed
    % into the json writer. We'll log an error here in a known good
    % format.

    Error_Dict = _{
                     message: "Error while trying to write a log entry",
                     loggable: Dict_String,
                     error: E_String,
                     severity: "ERROR"
                 },
    term_string(Dict, Dict_String),
    term_string(E, E_String),

    json_write_dict(user_error,
                    Error_Dict,
                    [width(0)]),
    with_output_to(user_error,
                   nl).

json_log_raw(Dict) :-
    log_format(text),
    !,
    (   get_dict(message, Dict, Message),
        get_dict(severity, Dict, Severity),
        get_dict(timestamp, Dict, Timestamp)
    ->  with_output_to(user_error,
                       format("[~w] ~w ~w~n", [Severity, Timestamp, Message]))
    ;   catch((with_output_to(string(Result),
                              json_write_dict(current_output,
                                              Dict,
                                              [width(0)])),
               with_output_to(user_error,
                              (   write("[WARNING] Log record without expected fields: "),
                                  write(Result),
                                  nl))),
              E,
              json_log_raw_text_error(E, Dict))).


json_log_raw(Dict) :-
    catch((with_output_to(string(Result),
                          json_write_dict(current_output,
                                          Dict,
                                          [width(0)])),
           with_output_to(user_error,
                          (   write(Result),
                              nl))),
          E,
          json_log_raw_error(E, Dict)).

generate_time(Time) :-
    get_time(Now),
    format_time(string(Time), '%FT%T.%f%:z', Now).

expand_operation_id(Operation_Id, _Dict) :-
    var(Operation_Id),
    !.
expand_operation_id(first(Operation_Id), Dict) :-
    !,
    Dict = json{
               id: Operation_Id,
               producer: "http://terminusdb.com/terminusdb-server",
               first: true
           }.
expand_operation_id(last(Operation_Id), Dict) :-
    !,
    Dict = json{
               id: Operation_Id,
               producer: "http://terminusdb.com/terminusdb-server",
               last: true
           }.
expand_operation_id(Operation_Id, Dict) :-
    Dict = json{
               id: Operation_Id,
               producer: "http://terminusdb.com/terminusdb-server"
           }.

expand_json_log(Dict, Operation_Id, Request_Id, Severity, Output) :-
    generate_time(Time),
    expand_operation_id(Operation_Id, Operation_Dict),
    include([_-V]>>(nonvar(V)), [severity-Severity,
                                 timestamp-Time,
                                 requestId-Request_Id,
                                 'logging.googleapis.com/operation'-Operation_Dict
                                ],
            Aux_Pairs),

    dict_create(Aux, json, Aux_Pairs),

    put_dict(Dict, Aux, Output).

:- dynamic saved_request/5.

generate_request_id(_Local_Id, Request_Id) :-
    % Generate a UUID for request ID
    uuid(UUID),
    atom_string(UUID, Request_Id).

generate_operation_id_from_stream(CGI, Request_Id) :-
    cgi_property(CGI, id(Local_Id)),
    !,
    (   saved_request(Local_Id, _, _, some(Request_Id), _)
    ->  true
    ;   generate_request_id(Local_Id, Request_Id)).
generate_operation_id_from_stream(_, _).

generate_request_id_from_stream(CGI, Request_Id) :-
    cgi_property(CGI, id(Local_Id)),
    generate_request_id(Local_Id, Request_Id),
    !.
generate_request_id_from_stream(_, _).

% A detached thread can inherit an erased request stream; that is not a request context.
current_cgi_stream(Stream) :-
    catch((current_output(Stream), is_cgi_stream(Stream)),
          error(existence_error(stream, _), _),
          fail).

generate_operation_id(Operation_Id) :-
    (   current_cgi_stream(Stream)
    ->  generate_operation_id_from_stream(Stream, Operation_Id)
    ;   Operation_Id = _).

generate_request_id(Request_Id) :-
    (   current_cgi_stream(Stream)
    ->  generate_request_id_from_stream(Stream, Request_Id)
    ;   Request_Id = _).

json_log(_Operation_Id, _Request_Id, Severity, _Dict) :-
    \+ log_enabled_for_level(Severity),
    !,
    true.
json_log(Operation_Id, Request_Id, Severity, Loggable) :-
    \+ is_dict(Loggable),
    !,
    format(string(Message), "~w", [Loggable]),
    Dict = _{message: Message},
    json_log(Operation_Id, Request_Id, Severity, Dict).
json_log(Operation_Id, Request_Id, Severity, Dict) :-
    expand_json_log(Dict, Operation_Id, Request_Id, Severity, Output),
    json_log_raw(Output),
    broadcast_log(Output).

%% broadcast_log(+LogEntry) is det.
%
%  Forward the log entry to any connected Rust webserver broadcast stream on
%  the 'actions' channel. Failures are ignored so logging never breaks because
%  of the webserver.
broadcast_log(Output) :-
    ignore(
        catch(
            '$appserver':appserver_broadcast_send(actions, Output),
            _Error,
            true
        )
    ).

json_log(Severity, Loggable) :-
    generate_operation_id(Operation_Id),
    generate_request_id(Request_Id),
    json_log(Operation_Id, Request_Id, Severity, Loggable).

%% json_log_rust(+Severity, +Loggable, +Timestamp) is det.
%
%  Entry point for log messages originating from the Rust webserver. The
%  Timestamp is a float of seconds since UNIX_EPOCH, captured at the moment
%  the log entry was created in Rust (send time), not when the dispatcher
%  thread drains the channel. This ensures accurate timestamps even when
%  the dispatcher is busy processing a request and log messages queue up.
json_log_rust(Severity, Loggable, Timestamp) :-
    (   \+ log_enabled_for_level(Severity)
    ->  true
    ;   (   is_dict(Loggable)
        ->  Dict = Loggable
        ;   format(string(Message), "~w", [Loggable]),
            Dict = _{message: Message}
        ),
        generate_operation_id(Operation_Id),
        generate_request_id(Request_Id),
        expand_json_log_with_timestamp(Dict, Operation_Id, Request_Id, Severity, Timestamp, Output),
        json_log_raw(Output),
        broadcast_log(Output)
    ).

%% expand_json_log_with_timestamp(+Dict, +Operation_Id, +Request_Id,
%%                                +Severity, +Timestamp, -Output) is det.
%
%  Like expand_json_log/5 but uses a pre-captured timestamp (float seconds
%  since epoch) instead of calling generate_time/1 at processing time.
expand_json_log_with_timestamp(Dict, Operation_Id, Request_Id, Severity, Timestamp, Output) :-
    stamp_date_time(Timestamp, Date, 0),
    format_time(string(Time), '%FT%T.%f%:z', Date),
    expand_operation_id(Operation_Id, Operation_Dict),
    include([_-V]>>(nonvar(V)), [severity-Severity,
                                 timestamp-Time,
                                 requestId-Request_Id,
                                 'logging.googleapis.com/operation'-Operation_Dict
                                ],
            Aux_Pairs),
    dict_create(Aux, json, Aux_Pairs),
    put_dict(Dict, Aux, Output).

json_log_error(Operation_Id, Request_Id, Loggable) :-
    json_log(Operation_Id, Request_Id, 'ERROR', Loggable).
json_log_error(Loggable) :-
    json_log('ERROR', Loggable).

json_log_error_formatted(Format, Arguments) :-
    format(string(Message), Format, Arguments),
    json_log_error(Message).

json_log_warning(Operation_Id, Request_Id, Loggable) :-
    json_log(Operation_Id, Request_Id, 'WARNING', Loggable).
json_log_warning(Loggable) :-
    json_log('WARNING', Loggable).

json_log_warning_formatted(Format, Arguments) :-
    format(string(Message), Format, Arguments),
    json_log_warning(Message).

json_log_notice(Operation_Id, Request_Id, Loggable) :-
    json_log(Operation_Id, Request_Id, 'NOTICE', Loggable).
json_log_notice(Loggable) :-
    json_log('NOTICE', Loggable).

json_log_notice_formatted(Format, Arguments) :-
    format(string(Message), Format, Arguments),
    json_log_notice(Message).

json_log_info(Operation_Id, Request_Id, Loggable) :-
    json_log(Operation_Id, Request_Id, 'INFO', Loggable).
json_log_info(Loggable) :-
    json_log('INFO', Loggable).

json_log_info_formatted(Format, Arguments) :-
    format(string(Message), Format, Arguments),
    json_log_info(Message).

json_log_debug(Operation_Id, Request_Id, Loggable) :-
    json_log(Operation_Id, Request_Id, 'DEBUG', Loggable).
json_log_debug(Loggable) :-
    json_log('DEBUG', Loggable).

json_log_debug_formatted(Format, Arguments) :-
    format(string(Message), Format, Arguments),
    json_log_debug(Message).

log_enabled_for_level(Severity) :-
    log_level(Level),
    log_enabled_for_level(Severity, Level).

log_enabled_for_level('ERROR', 'DEBUG').
log_enabled_for_level('ERROR', 'INFO').
log_enabled_for_level('ERROR', 'NOTICE').
log_enabled_for_level('ERROR', 'WARNING').
log_enabled_for_level('ERROR', 'ERROR').
log_enabled_for_level('WARNING', 'DEBUG').
log_enabled_for_level('WARNING', 'INFO').
log_enabled_for_level('WARNING', 'NOTICE').
log_enabled_for_level('WARNING', 'WARNING').
log_enabled_for_level('NOTICE', 'DEBUG').
log_enabled_for_level('NOTICE', 'INFO').
log_enabled_for_level('NOTICE', 'NOTICE').
log_enabled_for_level('INFO', 'DEBUG').
log_enabled_for_level('INFO', 'INFO').
log_enabled_for_level('DEBUG', 'DEBUG').

error_log_enabled :-
    log_enabled_for_level('ERROR').

warning_log_enabled :-
    log_enabled_for_level('WARNING').

notice_log_enabled :-
    log_enabled_for_level('NOTICE').

info_log_enabled :-
    log_enabled_for_level('INFO').

debug_log_enabled :-
    log_enabled_for_level('DEBUG').

% Helper to log HTTP warnings from message hooks (e.g., malformed cookies)
% This is used by bootstrap.pl and start.pl message_hook handlers
log_http_warning(Type, Term, Lines) :-
    % Format the message with details from Lines if present
    (   Lines \= [],
        with_output_to(string(Lines_String),
                      print_message_lines(current_output, '', Lines))
    ->  format(string(Message), '~w: ~w~nDetails: ~w', [Type, Term, Lines_String])
    ;   format(string(Message), '~w: ~w', [Type, Term])
    ),
    % Use centralized logging
    json_log_warning(Message).

