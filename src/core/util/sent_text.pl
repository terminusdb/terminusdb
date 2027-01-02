:- module(sent_text, [
              check_sent_octets/2,
              copy_sent_stream/3,
              sent_octets_text/3
          ]).

/** <module> Text that a client sends
 *
 * A sent text is UTF-8. A sent file can also be UTF-16 when it starts with
 * a byte order mark, because the file readers follow that mark. Any other
 * bytes are refused with their line: error(sent_text_not_utf8(Source, Line), _).
 *
 * Source is file(Name), form_part(Name) or request_body.
 */

:- use_module(library(plunit)).

%% check_sent_octets(+Source, +Octets) is det.
%
%  Octets is a string with one byte in each character.
check_sent_octets(Source, Octets) :-
    (   '$sent_text':octets_invalid_line(Octets, Line)
    ->  throw(error(sent_text_not_utf8(Source, Line), _))
    ;   true
    ).

%% copy_sent_stream(+Source, +Input, +Output) is det.
%
%  Copy octets while validating them as text, without collecting them in memory.
copy_sent_stream(Source, Input, Output) :-
    '$sent_text':copy_text_validating(Input, Output, Line),
    (   Line = 0
    ->  true
    ;   throw(error(sent_text_not_utf8(Source, Line), _))
    ).

%% sent_octets_text(+Source, +Octets, -Text) is det.
sent_octets_text(Source, Octets, Text) :-
    '$sent_text':decode_octets(Octets, Result),
    (   Result = text(Text)
    ->  true
    ;   Result = invalid_line(Line),
        throw(error(sent_text_not_utf8(Source, Line), _))
    ).

:- begin_tests(sent_text).

test(octets_become_text, [Text == "Br\u00F6d \u20AC"]) :-
    sent_octets_text(request_body, "Br\u00C3\u00B6d \u00E2\u0082\u00AC", Text).

test(empty_octets_become_empty_text, [Text == ""]) :-
    sent_octets_text(request_body, "", Text).

test(octets_that_are_not_utf8_name_their_line,
     [error(sent_text_not_utf8(form_part(payload), 2), _)]) :-
    sent_octets_text(form_part(payload), "a\nBr\u00F6d", _).

test(check_accepts_utf8_octets) :-
    check_sent_octets(request_body, "Br\u00C3\u00B6d").

test(check_names_the_line_of_other_octets,
     [error(sent_text_not_utf8(request_body, 3), _)]) :-
    check_sent_octets(request_body, "a\nb\n\u0080").

:- end_tests(sent_text).
