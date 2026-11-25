%%%-------------------------------------------------------------------
%%% @author Lukasz Opiola
%%% @copyright (C) 2013 ACK CYFRONET AGH
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc This module tests the functionality of onedata_logger module, using eunit tests.
%%% @end
%%%-------------------------------------------------------------------
-module(onedata_logger_tests).

-ifdef(TEST).
-include_lib("eunit/include/eunit.hrl").
-include("test/test_utils.hrl").

-export([log/2]).

-define(TLS_PROBE_TIMEOUT, 5000).
-define(NO_FURTHER_LOGS_TIMEOUT, 500).

main_test_() ->
    {setup,
        fun() ->
            onedata_logger:set_loglevel(notice),
            ctool:set_env(default_loglevel, debug)
        end,
        fun(_) ->
            ok
        end,
        [
            {"set/get_loglevel, set/get_default_loglevel",
                fun() ->
                    ?assertEqual(notice, onedata_logger:get_current_loglevel()),
                    ?assert(not onedata_logger:should_log(debug)),
                    ?assert(not onedata_logger:should_log(info)),
                    ?assert(onedata_logger:should_log(notice)),
                    ?assert(onedata_logger:should_log(critical)),
                    ?assert(onedata_logger:should_log(emergency)),
                    
                    onedata_logger:set_loglevel(error),
                    ?assert(not onedata_logger:should_log(debug)),
                    ?assert(not onedata_logger:should_log(info)),
                    ?assert(not onedata_logger:should_log(notice)),
                    ?assert(not onedata_logger:should_log(warning)),
                    ?assert(onedata_logger:should_log(error)),
                    ?assert(onedata_logger:should_log(critical)),
                    ?assert(onedata_logger:should_log(alert)),
                    ?assert(onedata_logger:should_log(emergency)),
                    ?assertEqual(error, onedata_logger:get_current_loglevel()),
                    
                    onedata_logger:set_loglevel(default),
                    ?assertEqual(onedata_logger:get_default_loglevel(), onedata_logger:get_current_loglevel()),
                    ?assert(onedata_logger:should_log(debug)),
                    ?assert(onedata_logger:should_log(info)),
                    ?assert(onedata_logger:should_log(notice)),
                    ?assert(onedata_logger:should_log(warning)),
                    ?assert(onedata_logger:should_log(error)),
                    ?assert(onedata_logger:should_log(critical)),
                    ?assert(onedata_logger:should_log(alert)),
                    ?assert(onedata_logger:should_log(emergency))
                end
            }
        ]
    }.


logger_interfacing_test_() ->
    {setup,
        fun() ->
            onedata_logger:set_loglevel(debug)
        end,
        [
            {"log, set/get_include_stacktrace, compute_message, logging macros",
                fun() ->
                    onedata_logger:log(debug, #{}, "debug message"),
                    onedata_logger:log(info, #{}, "info message"),
                    onedata_logger:log(warning, #{}, "warning message"),
                    onedata_logger:log(error, #{}, "error message"),
                    onedata_logger:log(emergency, #{}, "emergency message"),
                    ?debug("debug message"),
                    ?debug("debug ~ts", ["message"]),
                    ?info("info message"),
                    try throw(test) catch Class:Reason:Stacktrace ->
                        ?warning_exception("warning message", Class, Reason, Stacktrace),
                        ?critical_exception("critical message ~tp", [?MODULE], Class, Reason, Stacktrace)
                    end,
                    ?error("error message"),
                    ?emergency("emergency message")
                end
            }
        ]
    }.


% makes sure the ?autoformat macro works with different kinds of inputs;
% checks if the code compiles and does not crash in runtime, the visual
% examination of the formatted output must be done manually
autoformatter_test() ->
    eunit_utils:dump(io:printable_range()),
    Integer = 17,
    Float = -13.75,
    Atom = atom,
    Bool = true,
    List = [1,2,3] ++ str_utils:binary_to_unicode_list(?RAND_UNICODE_STR()),
    PrintableString = str_utils:binary_to_unicode_list(?RAND_UNICODE_STR()),
    MultilineString = "mul-\n\tti-\n\tline\n\t" ++ str_utils:binary_to_unicode_list(?RAND_UNICODE_STR(5)),
    RawBinary = <<<<C>> || C <- lists:seq(1, 255)>>,
    PrintableBinary = ?RAND_UNICODE_STR(),
    MultilineBinary = <<"mul-\n\tti-\n\tline\n\t", (?RAND_UNICODE_STR())/binary>>,
    Map = #{<<"key">> => value},
    Term = {tuple_with, {complex_terms, [<<"1">>, #{2 => [true, dont_know, false]}, lists:seq(1, 20)]}},

    AutoformatAll = ?autoformat(
        Integer,
        Float,
        Atom,
        Bool,
        List,
        PrintableString,
        MultilineString,
        RawBinary,
        PrintableBinary,
        MultilineBinary,
        Map,
        Term
    ),
    ?assertEqual(str_utils:format(
        "\n"
        "    Integer = ~tp\n"
        "    Float = ~tp\n"
        "    Atom = ~tp\n"
        "    Bool = ~tp\n"
        "    List = ~tp\n"
        "    PrintableString = ~ts\n"
        "    MultilineString = ~ts\n"
        "    RawBinary = ~tp\n"
        "    PrintableBinary = ~ts\n"
        "    MultilineBinary = ~ts\n"
        "    Map = ~tp\n"
        "    Term = ~tp", [
            Integer,
            Float,
            Atom,
            Bool,
            List,
            PrintableString,
            MultilineString,
            RawBinary,
            PrintableBinary,
            MultilineBinary,
            Map,
            Term
        ]
    ), onedata_logger:format_generic_log(AutoformatAll, [])),
    ?error(AutoformatAll),

    ?assertEqual(str_utils:format(
        "Test message with test arg: test arg 1\n"
        "    Integer = ~tp\n"
        "    Float = ~tp\n"
        "    Atom = ~tp\n"
        "    Bool = ~tp\n"
        "    List = ~tp\n"
        "    PrintableString = ~ts\n"
        "    MultilineString = ~ts\n"
        "    RawBinary = ~tp\n"
        "    PrintableBinary = ~ts\n"
        "    MultilineBinary = ~ts\n"
        "    Map = ~tp\n"
        "    Term = ~tp", [
            Integer,
            Float,
            Atom,
            Bool,
            List,
            PrintableString,
            MultilineString,
            RawBinary,
            PrintableBinary,
            MultilineBinary,
            Map,
            Term
        ]),
        onedata_logger:format_generic_log(?autoformat_with_msg("Test message with test arg: ~ts ~tp", ["test arg", 1],
            Integer,
            Float,
            Atom,
            Bool,
            List,
            PrintableString,
            MultilineString,
            RawBinary,
            PrintableBinary,
            MultilineBinary,
            Map,
            Term
        ), [])
    ),
    ?error(?autoformat_with_msg("Test message with test arg: ~ts ~tp", ["test arg", 1],
        Integer,
        Float,
        Atom,
        Bool,
        List,
        PrintableString,
        MultilineString,
        RawBinary,
        PrintableBinary,
        MultilineBinary,
        Map,
        Term
    )),

    ?assertEqual(
        "Test message, no args.\n"
        "    Atom = atom\n"
        "    Bool = true\n"
        "    Integer = 17\n"
        "    Float = -13.75",
        onedata_logger:format_generic_log(
            ?autoformat_with_msg("Test message, no args.", [Atom, Bool, Integer, Float]), []
        )
    ),
    ?error(?autoformat_with_msg("Test message, no args.", [Atom, Bool, Integer, Float])).


tls_server_alert_test_() ->
    [
        {"TLS server alerts are routed only to the dedicated handler",
            {timeout, 60, fun tls_server_alerts_are_routed_to_dedicated_handler/0}},
        {"ssl_server_log_level above notice silences TLS server alerts",
            {timeout, 60, fun ssl_server_log_level_silences_tls_server_alerts/0}}
    ].


tls_server_alerts_are_routed_to_dedicated_handler() ->
    with_tls_alert_capture(fun(Port) ->
        send_plain_http_to_tls_port(Port),
        ?assertMatch(
            {error, {tls_alert, {no_application_protocol, _}}},
            connect_with_unknown_alpn(Port)
        ),
        CapturedLogs = collect_captured_logs(),

        MatchedLogs = [LogEvent || {matched, LogEvent} <- CapturedLogs],
        ?assertEqual(2, length(MatchedLogs)),
        ?assert(lists:all(fun(LogEvent) -> is_tls_alert_report(LogEvent, server) end, MatchedLogs)),

        PassedLogs = [LogEvent || {passed, LogEvent} <- CapturedLogs],
        ?assertEqual([], [LogEvent || LogEvent <- PassedLogs, is_tls_alert_report(LogEvent, server)]),
        ?assertNotEqual([], [LogEvent || LogEvent <- PassedLogs, is_tls_alert_report(LogEvent, client)])
    end).


ssl_server_log_level_silences_tls_server_alerts() ->
    PrevServerLogLevel = ssl_utils:server_log_level(),
    ctool:set_env(ssl_server_log_level, error),
    try
        with_tls_alert_capture(fun(Port) ->
            send_plain_http_to_tls_port(Port),
            CapturedLogs = collect_captured_logs(),
            ?assertEqual([], [LogEvent || {_, LogEvent} <- CapturedLogs, is_tls_alert_report(LogEvent, server)])
        end)
    after
        ctool:set_env(ssl_server_log_level, PrevServerLogLevel)
    end.


%% logger handler callback - forwards the log events to the test process
log(LogEvent, #{config := #{test_pid := TestPid, tag := Tag}}) ->
    TestPid ! {Tag, LogEvent}.


with_tls_alert_capture(TestFun) ->
    {ok, _} = application:ensure_all_started(ssl),
    PrevLoglevel = onedata_logger:get_current_loglevel(),
    try
        ok = onedata_logger:set_loglevel(notice),
        % matched gets what tls_server_alerts.log would get, passed - what the generic handlers would get
        ok = add_capture_handler(test_tls_alerts_matched, matched, stop, log),
        ok = add_capture_handler(test_tls_alerts_passed, passed, log, stop),
        with_tls_listener(TestFun)
    after
        % the result is not matched, as the setup may have failed before adding the handler
        logger:remove_handler(test_tls_alerts_matched),
        logger:remove_handler(test_tls_alerts_passed),
        ok = onedata_logger:set_loglevel(PrevLoglevel)
    end.


add_capture_handler(HandlerId, Tag, FilterDefault, FilterAction) ->
    logger:add_handler(HandlerId, ?MODULE, #{
        config => #{test_pid => self(), tag => Tag},
        filter_default => FilterDefault,
        filters => [{tls_server_alert, {fun onedata_logger:filter_tls_server_alert/2, FilterAction}}]
    }).


with_tls_listener(TestFun) ->
    {ListenSocket, Port} = start_tls_listener(),
    try
        TestFun(Port)
    after
        ssl:close(ListenSocket)
    end.


% mirrors the TLS options of gui:build_ranch_opts/1 that matter for the alerts
start_tls_listener() ->
    #{server_config := ServerCertOpts} = public_key:pkix_test_data(#{
        server_chain => #{root => [], intermediates => [], peer => []},
        client_chain => #{root => [], intermediates => [], peer => []}
    }),
    {ok, ListenSocket} = ssl:listen(0, [
        {reuseaddr, true},
        {alpn_preferred_protocols, [<<"h2">>, <<"http/1.1">>]},
        {log_level, ssl_utils:server_log_level()}
        | ServerCertOpts
    ]),
    {ok, {_, Port}} = ssl:sockname(ListenSocket),
    spawn_link(fun() -> accept_tls_connections(ListenSocket) end),
    {ListenSocket, Port}.


accept_tls_connections(ListenSocket) ->
    case ssl:transport_accept(ListenSocket) of
        {ok, Socket} ->
            spawn(fun() -> ssl:handshake(Socket, ?TLS_PROBE_TIMEOUT) end),
            accept_tls_connections(ListenSocket);
        {error, _} ->
            ok
    end.


send_plain_http_to_tls_port(Port) ->
    {ok, Socket} = gen_tcp:connect("localhost", Port, [binary, {active, false}]),
    ok = gen_tcp:send(Socket, <<"GET / HTTP/1.1\r\nHost: localhost\r\n\r\n">>),
    % the server answers with an alert and closes the connection
    await_closed_by_peer(Socket).


await_closed_by_peer(Socket) ->
    case gen_tcp:recv(Socket, 0, ?TLS_PROBE_TIMEOUT) of
        {ok, _} -> await_closed_by_peer(Socket);
        {error, closed} -> ok
    end.


connect_with_unknown_alpn(Port) ->
    ssl:connect("localhost", Port, [
        {verify, verify_none},
        {alpn_advertised_protocols, [<<"unknown">>]}
    ], ?TLS_PROBE_TIMEOUT).


collect_captured_logs() ->
    receive
        {Tag, LogEvent} when Tag =:= matched orelse Tag =:= passed ->
            [{Tag, LogEvent} | collect_captured_logs()]
    after ?NO_FURTHER_LOGS_TIMEOUT ->
        []
    end.


is_tls_alert_report(#{msg := {report, #{alerter := _, alert := _, role := Role}}}, ExpectedRole) when Role =:= ExpectedRole ->
    true;
is_tls_alert_report(_LogEvent, _ExpectedRole) ->
    false.

-endif.
