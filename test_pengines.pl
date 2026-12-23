/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        J.Wielemaker@vu.nl
    WWW:           http://www.swi-prolog.org
    Copyright (c)  2017, VU University Amsterdam
    All rights reserved.

    Redistribution and use in source and binary forms, with or without
    modification, are permitted provided that the following conditions
    are met:

    1. Redistributions of source code must retain the above copyright
       notice, this list of conditions and the following disclaimer.

    2. Redistributions in binary form must reproduce the above copyright
       notice, this list of conditions and the following disclaimer in
       the documentation and/or other materials provided with the
       distribution.

    THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS
    "AS IS" AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT
    LIMITED TO, THE IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS
    FOR A PARTICULAR PURPOSE ARE DISCLAIMED. IN NO EVENT SHALL THE
    COPYRIGHT OWNER OR CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT,
    INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING,
    BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES;
    LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER
    CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT
    LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN
    ANY WAY OUT OF THE USE OF THIS SOFTWARE, EVEN IF ADVISED OF THE
    POSSIBILITY OF SUCH DAMAGE.
*/

:- module(test_pengines,
          [ test_pengines/0,
            pengine_server/0                    % start server
          ]).
:- use_module(library(plunit)).
:- use_module(library(lists)).
:- use_module(library(debug)).
:- use_module(library(pengines)).
:- use_module(library(pengines_sandbox)).
:- use_module(library(http/thread_httpd)).
:- use_module(library(http/http_dispatch)).
:- use_module(library(http/http_files)).
:- use_module(library(apply)).
:- use_module(library(process)).
:- use_module(library(readutil)).
:- use_module(library(settings)).

:- debug(pengine(delay)).
% run pengine server for remote tests in a separate process.
% :- debug(pengine(external_server)).

/** <module> Test suite for pengines
*/

test_pengines :-
    run_tests([ local_pengines,
                remote_pengines,
                application,
                pengine_sandbox,
                remote_error
              ]).

% :- debug(pengine(_)).

:- begin_tests(local_pengines).

test(simple, Results = [a,b,c]) :-
    pengine_create(
        [ src_text("p(a). p(b). p(c).")
        ]),
    collect(X, p(X), Results, []),
    assertion(no_more_pengines).
test(chunk, Results = [a,b,c]) :-
    pengine_create(
        [ src_text("p(a). p(b). p(c).")
        ]),
    collect(X, p(X), Results, [chunk(2)]),
    assertion(no_more_pengines).
test(chunk2, Results = [a,b,c]) :-
    pengine_create(
        [ src_text("p(a). p(b). p(c).")
        ]),
    collect_state(X, p(X), State, [chunk(2), next(2)]),
    Results = State.results,
    assertion(State.replies = 2),
    assertion(no_more_pengines).
test(stop, Results = [a,b]) :-
    pengine_create(
        [ src_text("p(a). p(b). p(c).")
        ]),
    collect(X, p(X), Results, [stop_after(2)]),
    assertion(no_more_pengines).
test(two, Sorted = [a,b,c,d,e,f]) :-
    pengine_create(
        [ src_text("p(a). p(b). p(c).")
        ]),
    pengine_create(
        [ src_text("p(d). p(e). p(f).")
        ]),
    collect(X, p(X), Results, []),
    msort(Results, Sorted),
    assertion(no_more_pengines).
test(alias, Name == pippi) :-
    pengine_create(
        [ alias(pippi),
          id(Id)
        ]),
    pengine_property(Id, alias(Name)),
    assertion(( pengine_property(Id, thread(Thread)),
                (   thread_property(Thread, alias(ThreadAlias))
                ->  ThreadAlias \== Name
                ;   true
                ))),
    collect(_, fail, Results, []),
    assertion(Results == []),
    assertion(no_more_pengines).
test(ask_simple, Results = [a,b,c]) :-
    pengine_create(
        [ ask(p(X)),
          template(X),
          src_text("p(a). p(b). p(c).")
        ]),
    collect(Results, []),
    assertion(no_more_pengines).
test(ask_fail, Results = []) :-
    pengine_create(
        [ ask(p(X)),
          template(X),
          src_text("p(_) :- fail.")
        ]),
    collect(Results, []),
    assertion(no_more_pengines).

:- end_tests(local_pengines).

:- begin_tests(remote_pengines,
               [ setup(pengine_server(_URL)),
                 cleanup(stop_pengine_server)
               ]).

test(simple, Results = [a,b,c]) :-
    pengine_server(Server),
    pengine_create(
        [ server(Server),
          src_text("p(a). p(b). p(c).")
        ]),
    collect(X, p(X), Results, []),
    assertion(no_more_pengines).
test(chunk, Results = [a,b,c]) :-
    pengine_server(Server),
    pengine_create(
        [ server(Server),
          src_text("p(a). p(b). p(c).")
        ]),
    collect(X, p(X), Results, [chunk(2)]),
    assertion(no_more_pengines).
test(stop, Results = [a,b]) :-
    pengine_server(Server),
    pengine_create(
        [ server(Server),
          src_text("p(a). p(b). p(c).")
        ]),
    collect(X, p(X), Results, [stop_after(2)]),
    assertion(no_more_pengines).
test(two, Sorted = [a,b,c,d,e,f]) :-
    pengine_server(Server),
    pengine_create(
        [ server(Server),
          src_text("p(a). p(b). p(c).")
        ]),
    pengine_create(
        [ server(Server),
          src_text("p(d). p(e). p(f).")
        ]),
    collect(X, p(X), Results, []),
    msort(Results, Sorted),
    assertion(no_more_pengines).
test(rpc_det, Xs == [1]) :-
    pengine_server(Server),
    findall(X, pengine_rpc(Server,
                           X = 1,
                           []),
            Xs),
    assertion(no_more_pengines).
test(rpc_all, Xs == [1,2,3]) :-
    pengine_server(Server),
    findall(X, pengine_rpc(Server,
                           member(X, [1,2,3]),
                           []),
            Xs),
    assertion(no_more_pengines).
test(rpc_first, X == 1) :-
    pengine_server(Server),
    pengine_rpc(Server,
                member(X, [1,2,3]),
                []),
    !,
    assertion(no_more_pengines).
test(rpc_fail, true) :-
    pengine_server(Server),
    \+ pengine_rpc(Server,
                   fail,
                   []),
    assertion(no_more_pengines).
test(pengine_and_rpc, Results = [a,b,c]) :-
    pengine_server(Server),
    pengine_create(
        [ server(Server),
          src_text("p(a). p(b). p(c).")
        ]),
    findall(R, pengine_rpc(Server, member(R, [1,2,3]), []), Rs),
    assertion(Rs == [1,2,3]),
    collect(X, p(X), Results, []),
    assertion(no_more_pengines).
test(simple_app, Results = [a,b,c]) :-
    pengine_server(Server),
    pengine_create(
        [ server(Server),
          application(papp)
        ]),
    collect(X, p1(X), Results, []),
    assertion(no_more_pengines).
test(noapp, error(existence_error(pengine_application, nopapp))) :-
    pengine_server(Server),
    pengine_create(
        [ server(Server),
          application(nopapp)
        ]),
    collect(X, p1(X), _Results, []),
    assertion(no_more_pengines).
test(ask_simple, Results = [a,b,c]) :-
    pengine_server(Server),
    pengine_create(
        [ ask(p(X)),
          template(X),
          server(Server),
          src_text("p(a). p(b). p(c).")
        ]),
    collect(Results, []),
    assertion(no_more_pengines).
test(ask_simple_no_template, Results = [p(a),p(b),p(c)]) :-
    pengine_server(Server),
    pengine_create(
        [ ask(p(_X)),
          server(Server),
          src_text("p(a). p(b). p(c).")
        ]),
    collect(Results, []),
    assertion(no_more_pengines).
test(rpc_nested, Xs == [1,2,3]) :-
    pengine_server(Server),
    setting(pengine_sandbox:allow_remote, Old),
    setup_call_cleanup(
        set_setting(pengine_sandbox:allow_remote, true),
        findall(X, pengine_rpc(Server,
                               pengine_rpc(Server,
                                           member(X, [1,2,3]),
                                           []),
                               []),
                Xs),
        set_setting(pengine_sandbox:allow_remote, Old)),
    assertion(no_more_pengines).
test(rpc_nested_denied,
     error(permission_error(access, remote_pengine, _))) :-
    pengine_server(Server),
    findall(X, pengine_rpc(Server,
                           pengine_rpc(Server,
                                       member(X, [1,2,3]),
                                       []),
                           []),
            _Xs).

:- end_tests(remote_pengines).

:- begin_tests(application).

test(simple, Results = [a,b,c]) :-
    pengine_create(
        [ application(papp)
        ]),
    collect(X, p1(X), Results, []),
    assertion(no_more_pengines).
test(self, true) :-
    pengine_create([ application(papp)
                   ]),
    collect(X, pengine_self(X), Results, []),
    Results = [Self],
    assertion(atom(Self)),
    assertion(no_more_pengines).
test(noapp, error(existence_error(pengine_application, nopapp))) :-
    pengine_create(
        [ application(nopapp)
        ]),
    collect(X, p1(X), _Results, []),
    assertion(no_more_pengines).

:- end_tests(application).

:- begin_tests(pengine_sandbox,
               [ cleanup(destroy_test_pengines)
               ]).

:- use_module(library(sandbox)).
:- use_module(library(pengines_io)).

sbx_safe(G) :-
    psbx:use_module(library(pengines)),
    safe_goal(psbx:G).

:- dynamic sbx_victim:secret/1.
sbx_victim:secret(1).

ask_once(Goal, Event) :-
    pengine_create([ask(Goal)]),
    pengine_event(create(_, Options), [timeout(10)]),
    option(answer(Answer), Options),
    (   Answer = destroy(_, Event0)
    ->  Event = Event0
    ;   Event = Answer
    ).

test(own_module, Event = success(_,_,_,_,_)) :-
    ask_once(assertz(secret(2)), Event).
test(other_module, [Event,Xs] = [error(_, error(permission_error(_,_,_),_)),[1]]) :-
    ask_once(sbx_victim:assertz(secret(2)), Event),
    findall(X, sbx_victim:secret(X), Xs).
test(src_predicates) :-
    sbx_safe(pengine_create([src_predicates([foo/1])])).
test(src_predicates, error(permission_error(list, qualified_predicate, _))) :-
    sbx_safe(pengine_create([src_predicates([lists:append/3])])).
test(src_predicates, error(permission_error(list, qualified_predicate, _))) :-
    sbx_safe(pengine_rpc('http://localhost/', true,
                         [src_predicates([lists:append/3])])).
test(src_predicates, error(instantiation_error)) :-
    sbx_safe(pengine_create(_)).
test(src_predicates_trusted, Options = [src_text(_)]) :-
    pengines:translate_local_sources([src_predicates([lists:append/3])],
                                     Options, user).
test(next) :-
    sbx_safe(pengine_next(x, [])).
test(next) :-
    sbx_safe(pengine_next(x, [chunk(2)])).
test(abort) :-
    sbx_safe(pengine_abort(x)).
test(stop) :-
    sbx_safe(pengine_stop(x, [])).
test(respond) :-
    sbx_safe(pengine_respond(x, input, [])).
test(remote_options) :-
    sbx_safe(pengine_rpc('https://example.org', true,
                         [ timeout(10),
                           proxy(proxy:8080),
                           authorization(basic(u,p)),
                           cacerts([system(root_certificates)])
                         ])).
test(remote_options, error(permission_error(use, option, _))) :-
    sbx_safe(pengine_rpc('https://example.org', true,
                         [cacerts([file('/etc/passwd')])])).
test(remote_options, error(permission_error(use, option, _))) :-
    sbx_safe(pengine_rpc('https://example.org', true,
                         [certificate_file('/etc/passwd')])).
test(remote_options, error(permission_error(use, option, _))) :-
    sbx_safe(pengine_rpc('https://example.org', true,
                         [post(file('/etc/passwd'))])).
test(remote_options, error(permission_error(use, option, _))) :-
    sbx_safe(pengine_destroy(x, [post(file('/etc/passwd'))])).
test(remote_options, error(permission_error(use, option, _))) :-
    sbx_safe(pengines:pengine_send(x, ping, [method(get)])).
test(remote_options, error(permission_error(use, option, _))) :-
    sbx_safe(pengine_create([user(admin)])).
test(remote_options, error(permission_error(call, sandboxed, _))) :-
    sbx_safe(pengine_rpc('https://example.org', true,
                         [cert_verify_hook(shell)])).
test(listing, error(permission_error(list, qualified_predicate, _))) :-
    pengines_io:pengine_listing(lists:append/3).
test(listing, error(permission_error(list, qualified_predicate, _))) :-
    pengines_io:pengine_listing([foo/1, lists:append/3]).
test(foreign_pengine, Error = error(permission_error(access, pengine, A), _)) :-
    destroy_test_pengines,
    pengine_create([id(A)]),
    call_cleanup(
        ( pengine_create([ id(B),
                           ask(catch(pengine_destroy(A, [force(true)]),
                                     E, true)),
                           template(E)
                         ]),
          first_answer(B, Error)
        ),
        pengine_destroy(A)).
test(own_child, Answer == true) :-
    destroy_test_pengines,
    pengine_create([ id(B),
                     ask(( pengine_create([id(C)]),
                           pengine_destroy(C),
                           Answer = true
                         )),
                     template(Answer)
                   ]),
    first_answer(B, Answer).
test(foreign_abort, Error = error(permission_error(access, pengine, A), _)) :-
    destroy_test_pengines,
    pengine_create([id(A)]),
    call_cleanup(
        ( pengine_create([ id(B),
                           ask(catch(pengine_abort(A), E, true)),
                           template(E)
                         ]),
          first_answer(B, Error)
        ),
        pengine_destroy(A)).
test(foreign_property,
     Error = error(permission_error(access, pengine, A), _)) :-
    destroy_test_pengines,
    pengine_create([id(A)]),
    call_cleanup(
        ( pengine_create([ id(B),
                           ask(catch(pengine_property(A, application(_)),
                                     E, true)),
                           template(E)
                         ]),
          first_answer(B, Error)
        ),
        pengine_destroy(A)).
test(property_enum, Answer == true) :-
    destroy_test_pengines,
    pengine_create([id(A)]),
    call_cleanup(
        ( pengine_create([ id(B),
                           ask(( pengine_self(Me),
                                 findall(Id, pengine_property(Id, self(Id)), Ids),
                                 sort(Ids, Sorted),
                                 (   Sorted == [Me]
                                 ->  Answer = true
                                 ;   Answer = Ids
                                 )
                               )),
                           template(Answer)
                         ]),
          first_answer(B, Answer)
        ),
        pengine_destroy(A)).
test(user_property, Answer == pengine_sandbox) :-
    pengine_create([ id(B),
                     user(bob),
                     ask(( pengine_self(Me),
                           pengine_property(Me, application(Answer))
                         )),
                     template(Answer)
                   ]),
    first_answer(B, Answer).
test(sandbox_next, Answer == b) :-
    destroy_test_pengines,
    pengine_create([ id(B),
                     ask(( pengine_create([ id(C),
                                            src_text("p(a). p(b)."),
                                            destroy(false)
                                          ]),
                           pengine_event(create(C, _), [listen(C), timeout(5)]),
                           pengine_ask(C, p(X), [template(X)]),
                           pengine_event(success(C, [a], _, _, true),
                                         [listen(C), timeout(5)]),
                           pengine_next(C, []),
                           pengine_event(success(C, [Answer], _, _, _),
                                         [listen(C), timeout(5)]),
                           pengine_destroy(C)
                         )),
                     template(Answer)
                   ]),
    first_answer(B, Answer).

first_answer(Pengine, Answer) :-
    pengine_event(Event, [listen(Pengine), timeout(10)]),
    (   event_answer(Event, Pengine, Answer)
    ->  true
    ;   Event == timeout
    ->  fail
    ;   first_answer(Pengine, Answer)
    ).

event_answer(create(Pengine, Props), Pengine, Answer) :-
    memberchk(answer(Event), Props),
    event_answer(Event, Pengine, Answer).
event_answer(destroy(Pengine, Event), Pengine, Answer) :-
    event_answer(Event, Pengine, Answer).
event_answer(Success, Pengine, Answer) :-
    compound(Success),
    Success =.. [success, Pengine, [Answer|_]|_].
event_answer(error(Pengine, Error), Pengine, Error).

destroy_test_pengines :-
    forall(pengines:child(_, Id),
           catch(pengine_destroy(Id, [force(true)]), _, true)),
    drain_pengine_events,
    retractall(pengines:child(_, _)).

drain_pengine_events :-
    pengine_event(Event, [timeout(0)]),
    Event \== timeout,
    !,
    drain_pengine_events.
drain_pengine_events.

:- end_tests(pengine_sandbox).

%   An error received from a remote pengine is data.  A bare
%   format(Fmt, Args) ball would be formatted when printed, and ~@ calls
%   a goal: a malicious server could run code on the client.  The client
%   passes it on as error(format(Fmt, Args), _), which is printed
%   without calling goals.

:- begin_tests(remote_error).

test(rpc_error, [ E = error(format(_,_), _), Ran == false ]) :-
    catch(pengines:process_event(error(id, format('~@', [test_pengines:mark])),
                                 _, _, []),
          E, true),
    printed_runs(E, Ran).
test(event_loop_error, [ E = error(format(_,_), _), Ran == false ]) :-
    catch(pengines:pengine_process_event(
                       error(id, format('~@', [test_pengines:mark])),
                       test_pengines:keep_error, _, []),
          _, true),
    retract(test_pengines:kept_error(E)),
    printed_runs(E, Ran).
test(other_error_unchanged, E =@= error(type_error(integer, a), _)) :-
    catch(pengines:process_event(error(id, error(type_error(integer, a), _)),
                                 _, _, []),
          E, true).

:- end_tests(remote_error).

:- dynamic kept_error/1.

keep_error(error(_, E)) :-
    assertz(kept_error(E)).

%!  printed_runs(+Error, -Ran) is det.
%
%   Print Error as print_message/2 does and tell whether mark/0 ran.

printed_runs(Error, Ran) :-
    nb_setval(test_pengines_ran, false),
    '$messages':translate_message(Error, Lines, []),
    with_output_to(string(_),
                   print_message_lines(current_output, '', Lines)),
    nb_getval(test_pengines_ran, Ran).

mark :-
    nb_setval(test_pengines_ran, true).


                 /*******************************
                 *          APPLICATION         *
                 *******************************/

:- pengine_application(papp).
:- use_module(papp:library(pengines)).

papp:p1(a).
papp:p1(b).
papp:p1(c).


                 /*******************************
                 *           UTILITIES          *
                 *******************************/

%!  collect(+Template, :Goal, -Results, +Options)
%
%   Collect answers from all pengines in Results.  Options:
%
%     * stop_after(N)
%     Stop collecting results after N answers
%     * next(N)
%     Passed to pengine_next/2
%
%   Other options are passed to pengine_ask/3.

collect(Results, Options) :-
    collect(-, -, Results, Options).

collect(Template, Goal, Results, Options) :-
    collect_state(Template, Goal, State, Options),
    Results = State.results.

collect_state(Template, Goal, State, Options) :-
    partition(next_option, Options, NextOptions, Options1),
    partition(state_option, Options1, StateOptions, AskOptions),
    dict_create(State, state,
                [ results([]),
                  replies(0),
                  options(#{ask:AskOptions, next:NextOptions})
                | StateOptions
                ]),
    pengine_event_loop(collect_handler(Template, Goal, State), []).

state_option(stop_after(_)).
next_option(next(_)).

collect_handler(Template, Goal, State, create(Id, _)) :-
    Goal \== (-),
    pengine_ask(Id, Goal, [template(Template)|State.options.ask]).
collect_handler(_, _, State, success(Id, Values, More)) :-
    append(State.results, Values, R1),
    b_set_dict(results, State, R1),
    Replies1 is State.replies+1,
    b_set_dict(replies, State, Replies1),
    (   StopAfter = State.get(stop_after),
        length(R1, Collected),
        Collected >= StopAfter
    ->  pengine_destroy(Id)
    ;   More == true
    ->  pengine_next(Id, State.options.next)
    ;   true
    ).

%!  no_more_pengines is semidet.
%
%   True if there are no more living pengines. Need to wait a little
%   because they die asynchronously.

no_more_pengines :-
    (   true
    ;   between(1, 10, _),
        sleep(0.01)
    ),
    \+ pengines:current_pengine(_,_,_,_,_,_),
    \+ pengines:child(_,_),
    !.


                 /*******************************
                 *          HTTP SERVER         *
                 *******************************/

:- pengine_sandbox:use_module(library(pengines)).
:- http_handler(/, http_reply_from_files(web, []), [prefix]).

:- dynamic
    pengine_server_port/1.

pengine_server(URL) :-
    debugging(pengine(external_server)),
    !,
    start_external_server(URL).
pengine_server(URL) :-
    local_server(URL).

local_server(URL) :-
    (   pengine_server_port(Port)
    ->  true
    ;   http_server(http_dispatch, [port(Port)]),
        asserta(pengine_server_port(Port))
    ),
    format(atom(URL), 'http://localhost:~d', [Port]).

stop_pengine_server :-
    pengine_server_pid(PID),
    !,
    process_kill(PID, hup),
    process_wait(PID, _Status).             % getting status 2??
%       assertion(Status == exit(0)).
stop_pengine_server :-
    retract(pengine_server_port(Port)),
    !,
    http_stop_server(Port, []).
stop_pengine_server.


                 /*******************************
                 *       EXTERNAL SERVER                *
                 *******************************/

:- dynamic pengine_server_pid/1.

start_external_server(URL) :-
    current_prolog_flag(executable, SWIPL),
    process_create(SWIPL,
                   [ '-q', '-f', 'test_pengines.pl',
                     '-g', 'pengine_server'
                   ],
                   [ stdout(pipe(Out)),
                     process(PID)
                   ]),
    read_line_to_string(Out, URL),
    assertion(string_concat('http://', _, URL)),
    asserta(pengine_server_pid(PID)),
    on_signal(hup, _, hangup).

hangup(_Signal) :-
    format(user_error, 'Got hangup~n', []),
    thread_send_message(main, done).

pengine_server :-
    local_server(URL),
    writeln(URL),
    thread_get_message(Done),
    format(user_error, 'Got ~p', [Done]).
