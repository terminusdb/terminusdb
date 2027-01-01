:- module(banner, [print_banner/0, print_banner/2]).

:- use_module(config(terminus_config), [terminusdb_version/1, log_format/1]).
:- use_module(library(terminus_store), [terminus_store_version/1]).
:- use_module(library(lists), [member/2, memberchk/2]).

%% print_banner is det.
%
%  Show the CowDuck greeting on stderr when a person is watching: stderr
%  is a terminal, the log format is not JSON and the banner is not
%  disabled through TERMINUSDB_NO_BANNER. Docker without -t, CI, pipes
%  and the MCP stdio protocol all fail the terminal check, so machine
%  consumers never see it. NO_COLOR or TERM=dumb print the same art
%  without escape codes; truecolor terminals get 24-bit colour, the rest
%  the 256-colour fallback.
print_banner :-
    stream_property(user_error, tty(true)),
    stream_property(user_output, tty(true)),
    \+ log_format(json),
    \+ getenv('TERMINUSDB_NO_BANNER', _),
    !,
    ignore(catch(
        (   banner_lines(greeting, Lines),
            color_mode(Mode),
            forall(member(Line, Lines), print_line(Mode, Line)),
            nl(user_error)
        ),
        _, true)).
print_banner.

%% print_banner(-Shown) is det.
%
%  As print_banner/0 but reports whether the banner was printed, so
%  callers like --version can leave their plain output out when it is
%  already part of the banner. Never fails.
print_banner(Banner_Mode, Shown) :-
    (   stream_property(user_error, tty(true)),
        stream_property(user_output, tty(true)),
        \+ log_format(json),
        \+ getenv('TERMINUSDB_NO_BANNER', _)
    ->  ignore(catch(
            (   banner_lines(Banner_Mode, Lines),
                color_mode(Color_Mode),
                forall(member(Line, Lines), print_line(Color_Mode, Line)),
                (   Banner_Mode == version
                ->  true
                ;   nl(user_error))
            ),
            _, true)),
        Shown = true
    ;   Shown = false
    ).

%% color_mode(-Mode) is det.
color_mode(plain) :-
    getenv('NO_COLOR', _), !.
color_mode(plain) :-
    getenv('TERM', 'dumb'), !.
color_mode(truecolor) :-
    getenv('COLORTERM', Term),
    memberchk(Term, [truecolor, '24bit']), !.
color_mode(ansi256).

% The art is 10 columns of Unicode block characters; colour per cell is
% fixed (foreground only), so each line is a list of Colour-Text segments
% plus the trailing styled text of lines 2-4.
banner_lines(greeting, Lines) :-
    terminusdb_version(Version),
    Lines = [
        [none-' ', grey-'▐▖', white-'▄▄▄▄', grey-'▗▌'],
        [white-'▜█▀████', grey-'▀█▛', pad-3, bold-['TerminusDB ', Version]],
        [face-' ▟▄████▄▙', pad-4, plain-'Knowledge Graph Database with Version Control'],
        [face-'▝▙▟████▙▟▘', pad-3, underline-'https://terminusdb.com/docs'],
        [feet-' ▄▟▖  ▗▙▄']
    ].
banner_lines(version, Lines) :-
    terminusdb_version(Version),
    current_prolog_flag(terminusdb_git_hash, Git_Hash),
    sub_atom(Git_Hash, 0, 8, _, Short_Hash),
    terminus_store_version(Store_Version),
    Lines = [
        [none-' ', grey-'▐▖', white-'▄▄▄▄', grey-'▗▌'],
        [white-'▜█▀████', grey-'▀█▛', pad-3, bold-['TerminusDB v', Version, ' (git ', Short_Hash, ')']],
        [face-' ▟▄████▄▙', pad-4, plain-['terminusdb-store v', Store_Version]],
        [face-'▝▙▟████▙▟▘', pad-3, underline-'https://terminusdb.com/docs'],
        [feet-' ▄▟▖  ▗▙▄']
    ].

print_line(Mode, Segments) :-
    write(user_error, '  '),
    forall(member(Segment, Segments), print_segment(Mode, Segment)),
    nl(user_error).

print_segment(_, none-Text) :-
    !, write(user_error, Text).
print_segment(_, pad-N) :-
    !, forall(between(1, N, _), write(user_error, ' ')).
print_segment(_, text-[]) :- !.
print_segment(Mode, bold-Parts) :-
    !, atomic_list_concat(Parts, '', Text),
    styled(user_error, Mode, bold, Text).
print_segment(Mode, underline-Text) :-
    !, styled(user_error, Mode, underline, Text).
print_segment(_, plain-Text) :-
    !, (   is_list(Text)
       ->  atomic_list_concat(Text, '', Concat),
           write(user_error, Concat)
       ;   write(user_error, Text)).
print_segment(plain, _Color-Text) :-
    !, write(user_error, Text).
print_segment(Mode, Color-Text) :-
    color_code(Mode, Color, Code),
    format(user_error, '~s~w\e[0m', [Code, Text]).

%% styled(+Stream, +Mode, +Style, +Text) is det.
%
%  bold and underline are escape sequences, so plain mode drops them.
styled(Stream, plain, _, Text) :-
    !, write(Stream, Text).
styled(Stream, _, bold, Text) :-
    !, format(Stream, '\e[1m~w\e[0m', [Text]).
styled(Stream, _, underline, Text) :-
    format(Stream, '\e[4m~w\e[0m', [Text]).

color_code(plain, _, '') :- !.
color_code(truecolor, grey, '\e[38;2;150;150;150m') :- !.
color_code(truecolor, white, '\e[38;2;245;245;245m') :- !.
color_code(truecolor, face, '\e[38;2;245;155;130m') :- !.
color_code(truecolor, feet, '\e[38;2;240;150;30m') :- !.
color_code(ansi256, grey, '\e[38;5;246m') :- !.
color_code(ansi256, white, '\e[38;5;255m') :- !.
color_code(ansi256, face, '\e[38;5;210m') :- !.
color_code(ansi256, feet, '\e[38;5;208m') :- !.
