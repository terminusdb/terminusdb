:- module(literals, [
              literal_to_string/2,
              literal_to_turtle/2,
              normalise_triple/2,
              reset_normalise_warning/0,
              object_storage/2,
              ground_object_storage/2,
              storage_object/2,
              date_string/2,
              date_time_string/2,
              remove_date_time_offset/9,
              time_string/2,
              duration_string/2,
              gyear_string/2,
              gmonth_string/2,
              gyear_month_string/2,
              gmonth_day_string/2,
              gday_string/2,
              current_xsd_date_time/1,
              uri_to_prefixed/3,
              schema_uri_to_prefixed/3,
              instance_uri_to_prefixed/3,
              prefixed_to_uri/3,
              prefixed_to_property/3,
              expanded_name_datatype/1,
              split_clark/3,
              qname_local/2,
              is_ncname/1,
              non_whitespace/1,
              lexical_to_clark/4,
              clark_to_lexical/3,
              anyuri_to_clark/4,
              uri_eq/3,
              add_duration_to_component/3,
              subtract_duration_from_component/3
          ]).

/** <module> Literals
 *
 * Literal handling
 *
 * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * */

:- reexport(core(util/syntax)).
:- use_module(library(pcre)).
:- use_module(library(apply)).
:- use_module(library(debug), [assertion/1]).
:- use_module(library(lists), [reverse/2]).
:- use_module(library(sort)).
:- use_module(core(util)).
:- use_module(core(util/xsd_parser), [ncname//0]).
:- use_module(core(triple/casting), [typecast/3, decimal_precision/1, rational_to_decimal_string/3]).
:- use_module(core(triple/base_type), [basetype_subsumption_of/2]).

/*
 * Decimal precision utilities (inlined to avoid circular dependency with casting.pl)
 */

/*
 * string_decimal_to_rational(+String, -Rational) is semidet.
 *
 * Parse decimal string to rational number for arbitrary precision.
 * Uses GMP-backed rationals to avoid floating-point precision loss.
 */
string_decimal_to_rational(String, Rational) :-
    % Handle negative numbers
    (   sub_string(String, 0, 1, _, "-")
    ->  sub_string(String, 1, _, 0, PositiveString),
        string_decimal_to_rational(PositiveString, PositiveRat),
        Rational is -PositiveRat
    ;   % Canonicalize: add leading zero if starts with decimal point
        % ".1" -> "0.1" per XSD canonical form
        (   sub_string(String, 0, 1, _, ".")
        ->  string_concat("0", String, CanonicalString),
            string_decimal_to_rational(CanonicalString, Rational)
        ;   % Split on decimal point to preserve original precision
            (   split_string(String, ".", "", [IntStr, FracStr])
            ->  % Has decimal point - track the precision
                (   IntStr = ""
                ->  % Empty integer part means leading decimal point (already handled above)
                    IntPart = 0
                ;   number_string(IntPart, IntStr)
                ),
                string_length(FracStr, FracLen),
                number_string(FracPart, FracStr),
                Denominator is 10^FracLen,
                Numerator is IntPart * Denominator + FracPart,
                Rational is Numerator rdiv Denominator
            ;   % No decimal point, just an integer
                number_string(Rational, String)
            )
        )
    ).

/*
 * date_time_string(-Date_Time,+String) is det.
 * date_time_string(+Date_Time,-String) is det.
 */
date_time_string(Date_Time,String) :-
    nonvar(Date_Time),
    !,
    % ToDo, add appropriate time zone! Doesn't work in xsd_time_string!
    Date_Time = date_time(Y,M,D,HH,MM,SS,NS),

    (   NS = 0
    ->  format(string(String),
               '~|~`0t~d~4+-~|~`0t~d~2+-~|~`0t~d~2+T~|~`0t~d~2+:~|~`0t~d~2+:~|~`0t~d~2+Z',
               [Y,M,D,HH,MM,SS])
    ;   0 is NS mod 1 000 000
    ->  MS is NS div 1 000 000,
        format(string(String),
               '~|~`0t~d~4+-~|~`0t~d~2+-~|~`0t~d~2+T~|~`0t~d~2+:~|~`0t~d~2+:~|~`0t~d~2+.~|~`0t~d~3+Z',
               [Y,M,D,HH,MM,SS,MS])
    ;   0 is NS mod 1 000
    ->  MuS is NS div 1 000,
        format(string(String),
               '~|~`0t~d~4+-~|~`0t~d~2+-~|~`0t~d~2+T~|~`0t~d~2+:~|~`0t~d~2+:~|~`0t~d~2+.~|~`0t~d~6+Z',
               [Y,M,D,HH,MM,SS,MuS])
    ;   format(string(String),
               '~|~`0t~d~4+-~|~`0t~d~2+-~|~`0t~d~2+T~|~`0t~d~2+:~|~`0t~d~2+:~|~`0t~d~2+.~|~`0t~d~9+Z',
               [Y,M,D,HH,MM,SS,NS])

    ).
date_time_string(Date_Time,String) :-
    % So expensive! Let's do this faster somehow.
    nonvar(String),
    !,
    atom_codes(String,Codes),
    phrase(dateTime(Y,M,D,HH,MM,SS,NS,Offset),Codes),
    remove_date_time_offset(Y,M,D,HH,MM,SS,NS,Offset, Date_Time).

date_time_stamp_string(Date_Time,String) :-
    nonvar(Date_Time),
    !,
    % ToDo, add appropriate time zone! Doesn't work in xsd_time_string!
    Date_Time = date_time(Y,M,D,HH,MM,SS,NS),
    (   NS = 0
    ->  format(string(String),
               '~|~`0t~d~4+-~|~`0t~d~2+-~|~`0t~d~2+T~|~`0t~d~2+:~|~`0t~d~2+:~|~`0t~d~2+Z',
               [Y,M,D,HH,MM,SS])
    ;   0 is NS mod 1 000 000
    ->  MS is NS div 1 000 000,
        format(string(String),
               '~|~`0t~d~4+-~|~`0t~d~2+-~|~`0t~d~2+T~|~`0t~d~2+:~|~`0t~d~2+:~|~`0t~d~2+.~|~`0t~d~3+Z',
               [Y,M,D,HH,MM,SS,MS])
    ;   0 is NS mod 1 000
    ->  MuS is NS div 1 000,
        format(string(String),
               '~|~`0t~d~4+-~|~`0t~d~2+-~|~`0t~d~2+T~|~`0t~d~2+:~|~`0t~d~2+:~|~`0t~d~2+.~|~`0t~d~6+Z',
               [Y,M,D,HH,MM,SS,MuS])
    ;   format(string(String),
               '~|~`0t~d~4+-~|~`0t~d~2+-~|~`0t~d~2+T~|~`0t~d~2+:~|~`0t~d~2+:~|~`0t~d~2+.~|~`0t~d~9+Z',
               [Y,M,D,HH,MM,SS,NS])

    ).
date_time_stamp_string(Date_Time,String) :-
    % So expensive! Let's do this faster somehow.
    nonvar(String),
    !,
    atom_codes(String,Codes),
    phrase(dateTimeStamp(Y,M,D,HH,MM,SS,NS,Offset),Codes),
    remove_date_time_offset(Y,M,D,HH,MM,SS,NS,Offset,Date_Time).

remove_date_time_offset(Y,M,D,HH,MM,SS,NS,Offset,date_time(Y1,M1,D1,HH1,MM1,SS_Floor,NS)) :-
    % time_offset//1 already emits SWI-Prolog's convention: seconds *west* of
    % Greenwich (+02:00 parses to -7200), matching date_time_stamp arg 7.
    date_time_stamp(date(Y, M, D, HH, MM, SS, Offset, -, -), TS),
    stamp_date_time(TS, date(Y1, M1, D1, HH1, MM1, SS1, 0, 'UTC', -), 'UTC'),
    SS_Floor is floor(SS1).

/*
 * add_duration_to_component(+Component, +Duration, -Result) is det.
 *
 * Calendar-aware duration addition. Handles year/month components via
 * calendar arithmetic and day/time via seconds. Result type matches
 * input unless sub-day time components are added to a date.
 */
add_duration_to_component(date(Y,M,D,O), duration(Sign,W,DY,DMo,DD0,DH,DMi,DS), End) :-
    DD is DD0 + 7 * W,
    Y1 is Y + Sign * DY,
    M1 is M + Sign * DMo,
    duration_normalize_year_month(Y1, M1, Y2, M2),
    duration_clamp_day(Y2, M2, D, D2),
    WholeDS is floor(DS),
    FracNS is Sign * round((DS - WholeDS) * 1000000000),
    DaySecs is Sign * (DD * 86400 + DH * 3600 + DMi * 60 + WholeDS),
    date_time_stamp(date(Y2,M2,D2,0,0,0,0,-,-), BaseStamp),
    (   FracNS < 0
    ->  Carry = -1, ENS is FracNS + 1000000000
    ;   Carry = 0, ENS = FracNS
    ),
    EndStamp is BaseStamp + DaySecs + Carry,
    stamp_date_time(EndStamp, date(EY,EM,ED,EHH,EMM,ESS,0,'UTC',-), 'UTC'),
    ESSF is floor(ESS),
    (   DH =:= 0, DMi =:= 0, DS =:= 0
    ->  End = date(EY,EM,ED,O)
    ;   End = date_time(EY,EM,ED,EHH,EMM,ESSF,ENS)
    ).
add_duration_to_component(date_time(Y,M,D,HH,MM,SS,NS), duration(Sign,W,DY,DMo,DD0,DH,DMi,DS), End) :-
    DD is DD0 + 7 * W,
    Y1 is Y + Sign * DY,
    M1 is M + Sign * DMo,
    duration_normalize_year_month(Y1, M1, Y2, M2),
    duration_clamp_day(Y2, M2, D, D2),
    % Split the duration seconds: whole seconds go through the timestamp (which
    % is float and must never carry nanoseconds), the fractional part is kept
    % as integer nanoseconds to avoid float error (0.1s -> 99999904ns).
    WholeDS is floor(DS),
    FracNS is Sign * round((DS - WholeDS) * 1000000000),
    DaySecs is Sign * (DD * 86400 + DH * 3600 + DMi * 60 + WholeDS),
    date_time_stamp(date(Y2,M2,D2,HH,MM,SS,0,-,-), BaseStamp),
    NS_Total is NS + FracNS,
    (   NS_Total < 0
    ->  Carry = -1, ENS is NS_Total + 1000000000
    ;   NS_Total >= 1000000000
    ->  Carry = 1, ENS is NS_Total - 1000000000
    ;   Carry = 0, ENS = NS_Total
    ),
    EndStamp is BaseStamp + DaySecs + Carry,
    stamp_date_time(EndStamp, date(EY,EM,ED,EHH,EMM,ESS1,0,'UTC',-), 'UTC'),
    ESSF is floor(ESS1),
    End = date_time(EY,EM,ED,EHH,EMM,ESSF,ENS).

/*
 * subtract_duration_from_component(+Component, +Duration, -Result) is det.
 *
 * Negate the duration sign and add.
 */
subtract_duration_from_component(Component, duration(Sign,W,Y,Mo,D,H,M,S), Start) :-
    NSign is Sign * -1,
    add_duration_to_component(Component, duration(NSign,W,Y,Mo,D,H,M,S), Start).

% Normalize month overflow/underflow: e.g. month 0 or 13.
% Uses floored division so that month 0 wraps to December of the previous year.
duration_normalize_year_month(Y, M, NY, NM) :-
    NM0 is ((M - 1) mod 12) + 1,
    NY is Y + div((M - 1), 12),
    NM = NM0.

% Clamp day to the maximum valid day for a given year/month.
duration_clamp_day(Y, M, D, CD) :-
    duration_days_in_month(Y, M, MaxD),
    CD is min(D, MaxD).

duration_days_in_month(_, 1, 31).
duration_days_in_month(Y, 2, 29) :- duration_is_leap(Y), !.
duration_days_in_month(_, 2, 28).
duration_days_in_month(_, 3, 31).
duration_days_in_month(_, 4, 30).
duration_days_in_month(_, 5, 31).
duration_days_in_month(_, 6, 30).
duration_days_in_month(_, 7, 31).
duration_days_in_month(_, 8, 31).
duration_days_in_month(_, 9, 30).
duration_days_in_month(_, 10, 31).
duration_days_in_month(_, 11, 30).
duration_days_in_month(_, 12, 31).

duration_is_leap(Y) :-
    0 =:= Y mod 4,
    (   0 =\= Y mod 100
    ->  true
    ;   0 =:= Y mod 400
    ).

/*
 * date_string(-Date,+String) is det.
 * date_string(+Date,-String) is det.
 */
date_string(Date,String) :-
    nonvar(Date),
    !,
    % ToDo, add appropriate time zone! Doesn't work in xsd_time_string!
    Date = date(Y,M,D,Offset),
    (   Offset =:= 0
    ->  format(string(String),
               '~|~`0t~d~4+-~|~`0t~d~2+-~|~`0t~d~2+',
               [Y,M,D])
    ;   offset_to_sign_hour_minute(Offset, Sign, Hour, Minute),
        format(string(String),
               '~|~`0t~d~4+-~|~`0t~d~2+-~|~`0t~d~2+~w~|~`0t~d~2+:~|~`0t~d~2+',
               [Y,M,D, Sign, Hour, Minute])
    ).
date_string(date(Y,M,D,Offset),String) :-
    % So expensive! Let's do this faster somehow.
    nonvar(String),
    !,
    atom_codes(String,Codes),
    phrase(date(Y,M,D,Offset),Codes).

gyear_string(GYear, String) :-
    nonvar(GYear),
    !,
    GYear = gyear(Year,Offset),
    (   Offset =:= 0
    ->  format(string(String), '~|~`0t~d~4+', [Year])
    ;   offset_to_sign_hour_minute(Offset,Sign,Hour,Minute),
        format(string(String), '~|~`0t~d~4+~w~|~`0t~d~2+:~|~`0t~d~2+', [Year,Sign,Hour,Minute])
    ).
gyear_string(gyear(Year,Offset), String) :-
    nonvar(String),
    !,
    atom_codes(String,Codes),
    phrase(gYear(Year,Offset),Codes).

gmonth_string(GMonth, String) :-
    nonvar(GMonth),
    !,
    GMonth = gmonth(Month,Offset),
    (   Offset =:= 0
    ->  format(string(String), '--~|~`0t~d~2+', [Month])
    ;   offset_to_sign_hour_minute(Offset,Sign,Hour,Minute),
        format(string(String), '--~|~`0t~d~2+~w~|~`0t~d~2+:~|~`0t~d~2+', [Month,Sign,Hour,Minute])
    ).
gmonth_string(gmonth(Month,Offset), String) :-
    nonvar(String),
    !,
    atom_codes(String,Codes),
    phrase(gMonth(Month,Offset),Codes).


gyear_month_string(GYearMonth, String) :-
    nonvar(GYearMonth),
    !,
    GYearMonth = gyear_month(Year,Month,Offset),
    (   Offset =:= 0
    ->  format(string(String), '~|~`0t~d~4+-~|~`0t~d~2+', [Year,Month])
    ;   offset_to_sign_hour_minute(Offset,Sign,Hour,Minute),
        format(string(String), '~|~`0t~d~4+-~|~`0t~d~2+~|~`0t~d~2+:~|~`0t~d~2+', [Year,Month,Sign,Hour,Minute])
    ).
gyear_month_string(gyear_month(Year,Month,Offset), String) :-
    nonvar(String),
    !,
    atom_codes(String,Codes),
    phrase(gYearMonth(Year,Month,Offset),Codes).

gmonth_day_string(GMonthDay, String) :-
    nonvar(GMonthDay),
    !,
    GMonthDay = gmonth_day(Month,Day,Offset),
    (   Offset =:= 0
    ->  format(string(String), '-~|~`0t~d~2+-~|~`0t~d~2+', [Month,Day])
    ;   offset_to_sign_hour_minute(Offset,Sign,Hour,Minute),
        format(string(String), '-~|~`0t~d~2+-~|~`0t~d~2+~w~|~`0t~d~2+:~|~`0t~d~2+', [Month,Day,Sign,Hour,Minute])
    ).
gmonth_day_string(gmonth_day(Month,Day,Offset), String) :-
    nonvar(String),
    !,
    atom_codes(String,Codes),
    phrase(gMonthDay(Month,Day,Offset),Codes).

gday_string(GDay, String) :-
    nonvar(GDay),
    !,
    GDay = gday(Day,Offset),
    (   Offset =:= 0
    ->  format(string(String), '---~|~`0t~d~2+', [Day])
    ;   offset_to_sign_hour_minute(Offset,Sign,Hour,Minute),
        format(string(String), '---~|~`0t~d~2+~w~|~`0t~d~2+:~|~`0t~d~2+', [Day,Sign,Hour,Minute])
    ).
gday_string(gday(Day,Offset), String) :-
    nonvar(String),
    !,
    atom_codes(String,Codes),
    phrase(gDay(Day,Offset),Codes).

offset_to_sign_hour_minute(Offset, Sign, Hour, Minute) :-
    nonvar(Offset),
    !,
    H_Off is Offset / 3600,
    M_Off is (Offset - (H_Off * 3600)) / 60,
    (   Offset >= 0
    ->  Sign = '+',
        Hour = H_Off,
        Minute = M_Off
    ;   Sign = '-',
        Hour is -H_Off,
        Minute is -M_Off).

/*
 * time_string(-Time,+String) is det.
 * time_string(+Time,-String) is det.
 */
time_string(Time,String) :-
    nonvar(Time),
    !,
    % ToDo, add appropriate time zone! Doesn't work in xsd_time_string!
    Time = time(HH,MM,SS),
    (   integer(SS)
    ->  format(string(String),
               '~|~`0t~d~2+:~|~`0t~d~2+:~|~`0t~d~2+Z',
               [HH,MM,SS])
    ;   S is floor(SS),
        MS is floor((SS - S) * 1000),
        format(string(String),
               '~|~`0t~d~2+:~|~`0t~d~2+:~|~`0t~d~2+.~|~`0t~d~3+Z',
               [HH,MM,S,MS])
    ).
time_string(time(HN,MN,SN),String) :-
    % So expensive! Let's do this faster somehow.
    nonvar(String),
    !,
    atom_codes(String,Codes),
    phrase(time(HH,MM,SS,NS,Offset),Codes),
    time_to_internal_time(time(HH,MM,SS,NS,Offset),time(HN,MN,SN)).

duration_string(Duration,String) :-
    nonvar(Duration),
    !,
    Duration = duration(S,W,Y,M,D,HH,MM,SS),
    (   S = 1
    ->  SP = ''
    ;   SP = '-'),
    (   W \= 0
    ->  format(atom(WP),'~wW',[W])
    ;   WP = ''),
    (   Y \= 0
    ->  format(atom(YP),'~wY',[Y])
    ;   YP = ''),
    (   M \= 0
    ->  format(atom(MP),'~wM',[M])
    ;   MP = ''),
    (   D \= 0
    ->  format(atom(DP),'~wD',[D])
    ;   DP = ''),
    (   \+ (HH =:= 0, MM =:= 0, SS =:= 0)
    ->  TP = 'T'
    ;   TP = ''),
    (   HH \= 0
    ->  format(atom(HHP),'~wH',[HH])
    ;   HHP = ''),
    (   MM \= 0
    ->  format(atom(MMP),'~wM',[MM])
    ;   MMP = ''),
    (   SS =\= 0
    ->  % seconds carry a GMP rational — render exact decimal digits,
        % never the `1r…` term form or f64 `…e-10` notation
        rational_to_decimal_string(SS, SS_Str, 49),
        format(atom(SSP),'~wS',[SS_Str])
    ;   SSP = ''),
    atomic_list_concat([SP,'P',WP,YP,MP,DP,TP,HHP,MMP,SSP],Atom0),
    % Zero duration: "P" alone is not valid ISO 8601. The canonical zero is
    % "PT0S" — seconds precision is the maximum-precision spelling.
    (   (Atom0 == 'P' ; Atom0 == '-P')
    ->  atom_concat(Atom0, 'T0S', Atom)
    ;   Atom = Atom0
    ),
    atom_string(Atom,String).
duration_string(duration(Sign,W,Y,M,D,HH,MM,SS),String) :-
    nonvar(String),
    !,
    atom_codes(String,Codes),
    phrase(duration(Sign,W,Y,M,D,HH,MM,SS),Codes).

current_xsd_date_time(XSD) :-
    get_time(Unix),
    stamp_date_time(Unix, date(YY,MM,DD,H,M,S,_,_,_), 0),
    SS is floor(S),
    % Force milisecond precision
    NS is floor((S - SS) * 1 000) * 1 000 000,
    date_time_string(date_time(YY,MM,DD,H,M,SS,NS),XSD).

is_number_type(Type) :-
    (   Type = 'http://www.w3.org/2001/XMLSchema#float'
    ;   Type = 'http://www.w3.org/2001/XMLSchema#double'
    ;   basetype_subsumption_of(Type, 'http://www.w3.org/2001/XMLSchema#decimal')
    ).

literal_to_string(X^^'http://www.w3.org/2001/XMLSchema#string', X) :-
    text(X).


/*
 * literal_to_turtle(+Literal,-Turtle_Literal) is det.
 *
 * Deal with precularities of rdf_process_turtle
 */
literal_to_turtle(String@Lang,literal(lang(Lang,S))) :-
    atom_string(S,String).
literal_to_turtle(Elt^^Type,literal(type(Type,S))) :-
    typecast(Elt^^Type, 'http://www.w3.org/2001/XMLSchema#string', Val^^_),
    atom_string(S,Val).

/*
 * turtle_to_literal(+Turtle_Literal,+Literal) is det.
 *
 * Deal with precularities of rdf_process_turtle
 */
turtle_to_literal(literal(lang(Lang,S)),String@Lang) :-
    (   atom(S)
    ->  atom_string(S,String)
    ;   S = String),
    !.
turtle_to_literal(literal(type(Type,A)),Val^^Type) :-
    atom_string(A,S),
    typecast(S^^'http://www.w3.org/2001/XMLSchema#string', Type, Val^^_),
    !.
turtle_to_literal(literal(L),String^^'http://www.w3.org/2001/XMLSchema#string') :-
    (   atom(L)
    ->  atom_string(L,String)
    ;   L = String).

:- dynamic normalise_warning_/0.

set_normalise_warning :-
    assertz(normalise_warning_).

reset_normalise_warning :-
    retractall(normalise_warning_).

normalise_triple(rdf(X,P,Y,G),rdf(XF,P,YF)) :-
    (   normalise_warning_
    ->  true
    ;   json_log_warning_formatted('Warning: ignoring graph ~q~n', [G]),
        set_normalise_warning
    ),
    normalise_triple(rdf(X,P,Y),rdf(XF,P,YF)).
normalise_triple(rdf(X,P,Y),rdf(XF,P,YF)) :-
    (   X = node(N)
    ->  atomic_list_concat(['_:',N], XF)
    ;   X = XF),

    (   Y = node(M)
    ->  atomic_list_concat(['_:',M], YF)
    %   Bare atom literal needs to be lifted.
    ;   Y = literal(_)
    ->  turtle_to_literal(Y,YF)
    %   Otherwise walk on by...
    ;   Y = YF).

ground_object_storage(String@Lang, lang(String,Lang)) :-
    !.
% CRITICAL: Handle xsd:decimal type - convert to rational then to string with full precision
% This clause must come BEFORE the generic rational clause to handle floats typed as decimals
ground_object_storage(Val^^Type, value(StorageVal,Type)) :-
    (   Type = 'http://www.w3.org/2001/XMLSchema#decimal'
    ;   Type = 'xsd:decimal'),
    !,
    % Convert to rational if needed (handles both floats and existing rationals)
    (   rational(Val)
    ->  Rational = Val
    ;   float(Val)
    ->  Rational is rationalize(Val)
    ;   number(Val)
    ->  Rational is rationalize(Val)
    ;   Rational = Val  % Already in correct form
    ),
    % Now convert rational to decimal string with full precision
    rational(Rational, Num, Den),
    (   Den =:= 1
    ->  StorageVal = Num  % Keep integers as integers
    ;   decimal_precision(Precision),
        rational_to_decimal_string(Rational, StorageVal, Precision)
    ).
% DO NOT convert xsd:decimal rationals - they need to stay as rationals for precision
ground_object_storage(Val^^Type, value(StorageVal,Type)) :-
    rational(Val),
    % Exclude xsd:decimal - it has its own storage handling to preserve precision
    \+ (Type = 'http://www.w3.org/2001/XMLSchema#decimal'),
    \+ (Type = 'xsd:decimal'),
    !,
    % If rational is an integer (denominator=1), keep as integer
    % For xsd:float/double: convert to float
    rational(Val, Num, Den),
    (   Den =:= 1
    ->  StorageVal = Num  % Keep integers as integers
    ;   % xsd:float/double: convert to float
        StorageVal is float(Val)
    ).
ground_object_storage(Val^^Type, value(Val,Type)) :-
    !.
ground_object_storage(O, node(O)).

/*
{{ ... }}
 * We can only make a concrete referrent if all parts are bound.
 */
nonvar_literal(String@Lang, lang(String,Lang)) :-
    nonvar(Lang),
    nonvar(String),
    !.
% CRITICAL: Handle xsd:decimal type - convert to rational then to string with full precision
% This clause must come BEFORE the generic rational clause to handle floats typed as decimals
nonvar_literal(Term^^Type, value(StorageTerm,Type)) :-
    nonvar(Term),
    (   Type = 'http://www.w3.org/2001/XMLSchema#decimal'
    ;   Type = 'xsd:decimal'),
    !,
    % Convert to rational if needed (handles both floats and existing rationals)
    (   rational(Term)
    ->  Rational = Term
    ;   float(Term)
    ->  Rational is rationalize(Term)
    ;   number(Term)
    ->  Rational is rationalize(Term)
    ;   Rational = Term  % Already in correct form
    ),
    % Now convert rational to decimal string with full precision
    rational(Rational, Num, Den),
    (   Den =:= 1
    ->  StorageTerm = Num  % Keep integers as integers
    ;   decimal_precision(Precision),
        rational_to_decimal_string(Rational, StorageTerm, Precision)
    ).
% CRITICAL: Handle xsd:double and xsd:float - canonicalize by converting to number
% This fixes the bug where 33 and 33.0 are treated as different values
nonvar_literal(Term^^Type, value(StorageTerm,Type)) :-
    nonvar(Term),
    (   Type = 'http://www.w3.org/2001/XMLSchema#double'
    ;   Type = 'xsd:double'
    ;   Type = 'http://www.w3.org/2001/XMLSchema#float'
    ;   Type = 'xsd:float'),
    !,
    % Convert string to number for canonical representation
    (   number(Term)
    ->  NumericTerm = Term
    ;   atom_number(Term, NumericTerm)
    ->  true
    ;   number_string(NumericTerm, Term)
    ->  true
    ;   NumericTerm = Term  % Keep as-is if not convertible
    ),
    % Convert to float for IEEE 754 representation
    StorageTerm is float(NumericTerm).
% CRITICAL: Convert rationals for Rust storage (for non-decimal types)
nonvar_literal(Term^^Type, value(StorageTerm,Type)) :-
    nonvar(Term),
    rational(Term),
    !,
    % If rational is an integer (denominator=1), keep as integer
    % For xsd:float/double: convert to float
    rational(Term, Num, Den),
    (   Den =:= 1
    ->  StorageTerm = Num  % Keep integers as integers
    ;   % xsd:float/double: convert to float
        StorageTerm is float(Term)
    ).
nonvar_literal(Term^^Type, value(Term,Type)) :-
    nonvar(Type),
    nonvar(Term),
    !.
nonvar_literal(Val^^Type, _) :-
    once(var(Val) ; var(Type)),
    !.
nonvar_literal(Val@Lang, _) :-
    once(var(Val) ; var(Lang)),
    !.
nonvar_literal(id(Id), id(Id)) :-
    !.
nonvar_literal(O, node(S)) :-
    nonvar(O),
    atom_string(O,S).

object_storage(O,V) :-
    nonvar(O),
    !,
    nonvar_literal(O,V).
object_storage(_O,_V). % Do nothing if input is a variable

storage_atom(TS,T) :-
    var(T),
    !,
    TS = T.
storage_atom(TS,T) :-
    (   atom(T)
    ->  TS = T
    ;   atom_string(TS,T)).

storage_value(X,V) :-
    var(V),
    !,
    X = V.
storage_value(X,V) :-
    (   string(V)
    ->  X = V
    ;   atom_string(V,X)).

storage_literal(X1^^T1,X3^^T2) :-
    storage_atom(T1,T2),
    storage_value(X1,X2),
    % Exclude xsd:decimal from number_string conversion
    % xsd:decimal needs to stay as string to preserve 20-digit precision
    % It will be handled specially by storage_object which converts to rational
    (   is_number_type(T2),
        \+ (T2 = 'http://www.w3.org/2001/XMLSchema#decimal'),
        \+ (T2 = 'xsd:decimal')
    ->  (   string(X2)
        ->  number_string(X3,X2)
        ;   X2 = X3)
    % xsd:decimal: pass through as string (will be converted by storage_object)
    ;   (   T2 = 'http://www.w3.org/2001/XMLSchema#decimal'
        ;   T2 = 'xsd:decimal')
    ->  X2 = X3
    % NOTE: This is considered special because the anyURI condition
    % used to be less strict.
    % There may be data in the DB that does not meet the current
    % datatype specification.
    ;   T2 = 'http://www.w3.org/2001/XMLSchema#anyURI'
    ->  X2 = X3
    ;   typecast(X2^^'http://www.w3.org/2001/XMLSchema#string',T2,
                 X3^^_)
    ).
storage_literal(X1@L1,X2@L2) :-
    storage_atom(L1,L2),
    storage_value(X1,X2).

storage_object(lang(S,L),S@L).
% Special handling for xsd:decimal - convert strings/floats from storage back to rationals
storage_object(value(Val,T),Rational^^T) :-
    (   T = 'http://www.w3.org/2001/XMLSchema#decimal'
    ;   T = 'xsd:decimal'),
    !,
    % xsd:decimal can be stored as string (new way with full precision) or float (legacy)
    (   string(Val)
    ->  % New way: stored as decimal string with full 20-digit precision
        string_decimal_to_rational(Val, Rational)
    ;   number(Val)
    ->  % Legacy way: stored as float, convert via string (loses precision)
        format(string(S), "~w", [Val]),
        string_decimal_to_rational(S, Rational)
    ;   throw(error(type_error(decimal_value, Val), _))
    ).
storage_object(value(S,T),S^^T) :-
    !.
storage_object(id(Id),id(Id)).
storage_object(node(S),O) :-
    (   nonvar(O)
    ->  (   atom(O)
        ->  atom_string(O,S)
        ;   O = S)
    ;   atom_string(O,S)).

try_prefix_uri(X,_,X) :-
    nonvar(X),
    X = _A:_B,
    !.
try_prefix_uri(URI,[],URI) :-
    !.
try_prefix_uri(URI,[Prefix-URI_Base|_], Prefixed) :-
    atom(URI_Base),
    escape_pcre(URI_Base,URI_Escaped),
    atomic_list_concat(['^(?P<base>',URI_Escaped,')(?P<rest>.*)$'], Pattern),
    re_matchsub(Pattern, URI, Match, []),
    atom_string(Suffix,Match.rest),
    Prefixed = Prefix : Suffix,
    !.
try_prefix_uri(URI,[_|Rest], Prefixed) :-
    try_prefix_uri(URI,Rest, Prefixed).

length_comp((<),A-_,B-_) :-
    string_length(A,N),
    string_length(B,M),
    N < M,
    !.
length_comp((>),A-_,B-_) :-
    string_length(A,N),
    string_length(B,M),
    N > M,
    !.
% choose lexical if length is identical
length_comp((<),A-_,B-_) :-
    A @< B,
    !.
length_comp((>),A-_,B-_) :-
    A @> B,
    !.
length_comp((=),_,_).

is_special_context_element(A-_) :-
    atom_concat('@', _, A).

uri_to_prefixed(URI, Ctx, Prefixed) :-
    dict_pairs(Ctx,_,Pairs),
    exclude(is_special_context_element, Pairs, Normal_Pairs),
    predsort(length_comp, Normal_Pairs, Sorted_Pairs),
    try_prefix_uri(URI,Sorted_Pairs,Prefixed).

schema_uri_to_prefixed(URI, Ctx, Prefixed) :-
    Schema_URI = (Ctx.'@schema'),
    atom_concat(Schema_URI, Prefixed, URI),
    !.
schema_uri_to_prefixed(URI, Ctx, Prefixed) :-
    uri_to_prefixed(URI, Ctx, Prefixed).

instance_uri_to_prefixed(URI, Ctx, Prefixed) :-
    Instance_URI = (Ctx.'@base'),
    atom_concat(Instance_URI, Prefixed, URI),
    !.
instance_uri_to_prefixed(URI, Ctx, Prefixed) :-
    uri_to_prefixed(URI, Ctx, Prefixed).

uri_eq(Uri1, Uri2, Prefixes) :-
    prefixed_to_uri(Uri1, Prefixes, UriExp1),
    prefixed_to_uri(Uri2, Prefixes, UriExp2),
    atom_string(Uri, UriExp1),
    atom_string(Uri, UriExp2).

prefixed_to_uri(Prefix:Suffix, Ctx, URI) :-
    (   get_dict(Prefix, Ctx, Base)
    ->  true
    ;   throw(error(prefix_error(Prefix, Suffix), _))
    ),
    !,
    atomic_list_concat([Base, Suffix], URI).
prefixed_to_uri(X, Ctx, URI) :-
    atom(X),
    \+ uri_has_protocol(X),
    !,
    (   get_dict('@base', Ctx, Base)
    ->  true
    ;   throw(error(prefix_error('@base', X), _))
    ),
    atomic_list_concat([Base, X], URI).
prefixed_to_uri(URI, _, URI).

prefixed_to_property(Term, Ctx, URI) :-
    get_dict('@schema', Ctx, Schema),
    put_dict('@base', Ctx, Schema, New_Ctx),
    prefixed_to_uri(Term, New_Ctx, URI).

/*
 * Expanded names: xsd:QName and xbrl:SQName.
 *
 * The storage form is always Clark notation `{uri}local`. The lexical edge
 * form is `prefix:local` (OIM §3.1: split on the FIRST colon; the prefix is
 * an NCName bound in the active prefix map; the localname is any
 * non-whitespace string, colons included — xsd:QName additionally requires
 * an NCName localname).
 *
 * Rendering performs an exact whole-namespace URI->prefix lookup only.
 * Longest-prefix substring matching (as uri_to_prefixed uses for IRIs) must
 * NOT be used here: it would corrupt a namespace that merely shares a
 * leading substring with a bound URI.
 */

expanded_name_datatype('http://www.w3.org/2001/XMLSchema#QName').
expanded_name_datatype('https://xbrl.org/2021SQName').

is_ncname(S) :-
    atom_codes(S,C),
    phrase(xsd_parser:ncname,C,[]).

non_whitespace(S) :-
    \+ (sub_atom(S,_,1,_,C), char_type(C,white)).

% split_clark(+Clark, -Ns, -Local) is semidet.
% Namespace is delimited by the first '}' (SQName locals may contain '}').
split_clark(Clark, Ns, Local) :-
    sub_atom(Clark, 0, 1, _, '{'),
    once(sub_atom(Clark, Before, 1, _, '}')),
    Ns_Length is Before - 1,
    Ns_Length > 0,
    sub_atom(Clark, 1, Ns_Length, _, Ns),
    Local_Before is Before + 1,
    sub_atom(Clark, Local_Before, Local_Length, 0, Local),
    Local_Length > 0.

qname_local(Clark, Local) :-
    split_clark(Clark, _, Local).

% Localname grammar beyond the shared non-whitespace rule: xsd:QName
% requires an NCName; xbrl:SQName accepts anything non-whitespace.
expanded_name_local_ok(Local, 'http://www.w3.org/2001/XMLSchema#QName') :-
    !,
    is_ncname(Local).
expanded_name_local_ok(_, _).

% lexical_to_clark(+Lexical, +Prefixes:dict, +TypeURI, -Clark) is det.
% Accepts `prefix:local` (expanded via Prefixes) or `{uri}local` Clark input
% (validated, kept verbatim). Throws casting_error on malformed input or an
% unbound prefix.
lexical_to_clark(Lexical, Prefixes, TypeURI, Clark) :-
    (   split_clark(Lexical, _Ns, Local)
    ->  (   non_whitespace(Local),
            expanded_name_local_ok(Local, TypeURI)
        ->  Clark = Lexical
        ;   throw(error(casting_error(Lexical, TypeURI), _)))
    ;   (   sub_atom(Lexical, Before, 1, _, ':'), % leftmost ':'
            sub_atom(Lexical, 0, Before, _, Prefix),
            Local_Before is Before + 1,
            sub_atom(Lexical, Local_Before, _, 0, Local),
            Prefix \= '',
            is_ncname(Prefix),
            Local \= '',
            non_whitespace(Local),
            expanded_name_local_ok(Local, TypeURI)
        ->  (   get_dict(Prefix, Prefixes, URI)
            ->  atomic_list_concat(['{', URI, '}', Local], Clark)
            ;   throw(error(unbound_prefix(Prefix, Lexical, TypeURI), _)))
        ;   throw(error(casting_error(Lexical, TypeURI), _)))
    ).

% clark_to_lexical(+Clark, +Prefixes:dict, -Lexical) is det.
% Exact-match URI->prefix lookup; smallest prefix on ties; Clark verbatim
% when the namespace is unbound or the input is not Clark-shaped.
% Output is always a string, matching the xsd:string cast convention.
clark_to_lexical(Clark, Prefixes, Lexical) :-
    (   split_clark(Clark, Ns, Local)
    ->  % exact-match key enumeration; '@'-keys are context keywords, not bindings.
        % Dict values may be atoms or strings — compare textually like
        % anyuri_expansion_split does, or a string-valued map misses.
        findall(P, (get_dict(P, Prefixes, Ns0),
                    \+ sub_atom(P, 0, 1, _, '@'),
                    atomic(Ns0),
                    atom_string(Ns0, Ns)),
                Candidates),
        (   Candidates = []
        ->  Lexical0 = Clark
        ;   sort(Candidates, [Prefix|_]),
            atomic_list_concat([Prefix, Local], ':', Lexical0)
        )
    ;   Lexical0 = Clark
    ),
    (   atom(Lexical0)
    ->  atom_string(Lexical0, Lexical)
    ;   Lexical = Lexical0
    ).

/*
 * anyuri_to_clark(+AnyURI, +Prefixes:dict, +TypeURI, -Clark) is det.
 *
 * xsd:anyURI carries a raw IRI, not a `prefix:local` lexical, so the split
 * resolves against the prefix map in the other direction: an expansion that
 * prefixes the IRI (longest wins) gives the namespace. `prefix:local` input
 * and `{uri}local` input are still honoured. An IRI whose namespace is not
 * bound in the map raises casting_error — the namespace boundary is not
 * guessable without ambiguity, so the prefix must be declared first.
 */
anyuri_to_clark(AnyURI, Prefixes, TypeURI, Clark) :-
    (   split_clark(AnyURI, _Ns, Local)
    ->  (   expanded_name_local_ok(Local, TypeURI)
        ->  Clark = AnyURI
        ;   throw(error(casting_error(AnyURI, TypeURI), _)))
    ;   anyuri_expansion_split(AnyURI, Prefixes, Ns, Local)
    ->  clark_or_error(AnyURI, Ns, Local, TypeURI, Clark)
    ;   anyuri_lexical_split(AnyURI, Prefixes, Ns, Local)
    ->  clark_or_error(AnyURI, Ns, Local, TypeURI, Clark)
    ;   throw(error(casting_error(AnyURI, TypeURI), _))
    ).

% Longest bound expansion that is a prefix of the IRI wins.
anyuri_expansion_split(AnyURI, Prefixes, Ns, Local) :-
    findall(Len-Ns0,
            (   get_dict(_P, Prefixes, Ns0),
                atomic(Ns0),
                atom_string(Ns0, Ns_String),
                string_length(Ns_String, Len),
                Len > 0,
                sub_atom(AnyURI, 0, Len, _, Ns_String)),
            Matches),
    Matches \= [],
    sort(0, @>=, Matches, [Len-Ns|_]),
    atom_string(Ns, Ns_String),
    sub_atom(AnyURI, Len, Local_Len, 0, Local),
    Local_Len > 0.

% `prefix:local` input: leftmost colon, NCName prefix bound in the map.
anyuri_lexical_split(AnyURI, Prefixes, Ns, Local) :-
    sub_atom(AnyURI, Before, 1, _, ':'),
    Before > 0,
    sub_atom(AnyURI, 0, Before, _, Prefix),
    is_ncname(Prefix),
    get_dict(Prefix, Prefixes, Ns),
    Local_Before is Before + 1,
    sub_atom(AnyURI, Local_Before, Local_Len, 0, Local),
    Local_Len > 0.

clark_or_error(AnyURI, Ns, Local, TypeURI, Clark) :-
    (   non_whitespace(Local),
        expanded_name_local_ok(Local, TypeURI)
    ->  atomic_list_concat(['{', Ns, '}', Local], Clark)
    ;   throw(error(casting_error(AnyURI, TypeURI), _))).

:- begin_tests(turtle_literal_marshalling).

test(literal_to_string, []) :-
    \+ literal_to_string(42^^'http://www.w3.org/2001/XMLSchema#string', _),
    \+ literal_to_string("a"^^'http://www.w3.org/2001/XMLSchema#boolean', _),
    literal_to_string('http://b'^^'http://www.w3.org/2001/XMLSchema#string', 'http://b').

test(date, []) :-
    literal_to_turtle(date_time(-228, 10, 10, 0, 0, 0, 0)^^'http://www.w3.org/2001/XMLSchema#dateTime', literal(type('http://www.w3.org/2001/XMLSchema#dateTime','-228-10-10T00:00:00Z'))).

test(bool, []) :-
    literal_to_turtle(false^^'http://www.w3.org/2001/XMLSchema#boolean', literal(type('http://www.w3.org/2001/XMLSchema#boolean',false))).

test(double, []) :-
    literal_to_turtle(33.4^^'http://www.w3.org/2001/XMLSchema#double', literal(type('http://www.w3.org/2001/XMLSchema#double','33.4'))).

test(storage_object_typed_literal_deterministic, []) :-
    choice_points(Before),
    storage_object(value("x", 'http://www.w3.org/2001/XMLSchema#string'), Value^^_),
    choice_points(After),
    assertion(Value == "x"),
    assertion(After =:= Before).

:- end_tests(turtle_literal_marshalling).
