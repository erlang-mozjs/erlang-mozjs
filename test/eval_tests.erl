%% SPDX-FileCopyrightText: 2009-2010 Basho Technologies
%% SPDX-FileCopyrightText: 2020-2026 Peter Lemenkov <lemenkov@gmail.com>
%% SPDX-License-Identifier: Apache-2.0

-module(eval_tests).

-include_lib("eunit/include/eunit.hrl").

basic_js_test_() ->
    {setup,
        fun() -> {ok, Handle} = mozjs_nif:sm_init(8, 8), Handle end,
        fun(Handle) -> mozjs_nif:sm_stop(Handle) end,
        fun(Handle) ->
            [
                %% Basic variable testing
                {"define variable", ?_assertEqual(ok, js:define(Handle, <<"var x = 100;">>))},
                {"evaluate variable", ?_assertEqual({ok, 100}, js:eval(Handle, <<"x;">>))},
                {"define empty data", ?_assertEqual(ok, js:define(Handle, ""))},

                %% Basic function testing
                {"define fun add_two",
                    ?_assertEqual(
                        ok,
                        js:define(Handle, <<"function add_two(x, y) { return x + y; };">>)
                    )},
                {"use fun add_two for numbers",
                    ?_assertEqual({ok, 95}, js:call(Handle, <<"add_two">>, [85, 10]))},
                {"use fun add_two for strings",
                    ?_assertEqual(
                        {ok, <<"testing123">>},
                        js:call(Handle, <<"add_two">>, [<<"testing">>, <<"123">>])
                    )},

                {"define subtract fun as var",
                    ?_assertEqual(
                        ok,
                        js:define(
                            Handle,
                            <<"var f = function(x, y) \n{ return y - x; \n};">>
                        )
                    )},
                {"use subtract fun",
                    ?_assertEqual({ok, 75}, js:call(Handle, <<"f">>, [10, 85]))},

                {"define JSON extraction fun",
                    ?_assertEqual(
                        ok,
                        js:define(
                            Handle,
                            <<"function get_first(data) { return data[\"first\"]; };">>
                        )
                    )},
                {"use JSON extraction fun",
                    ?_assertEqual(
                        {ok, <<"abc">>},
                        js:call(Handle, <<"get_first">>, [#{<<"first">> => <<"abc">>}])
                    )},

                %% Regression test case for embedded error properties in function return values
                {"define JSON returning fun",
                    ?_assertEqual(
                        ok,
                        js:define(
                            Handle,
                            <<"function return_error_property() { return [{\"value\": \"some_value\", \"list\": [{\"error\": \"some_error\"}]}]; }">>
                        )
                    )},
                {"use JSON returning fun",
                    ?_assertEqual(
                        {ok, [
                            #{
                                <<"value">> => <<"some_value">>,
                                <<"list">> => [#{<<"error">> => <<"some_error">>}]
                            }
                        ]},
                        js:call(Handle, <<"return_error_property">>, [])
                    )},

                %% Regression test case for github issue basho/erlang_js#42 - quotes in anonymous functions
                {"define anonymous fun with quotes",
                    ?_assertEqual(
                        {ok, [<<"foo">>, <<"bar">>]},
                        js:call(Handle, <<"function(x) { return x.split(\" \"); }">>, [
                            <<"foo bar">>
                        ])
                    )}
            ]
        end}.

binding_test_() ->
    {setup,
        fun() -> {ok, Handle} = mozjs_nif:sm_init(8, 8), Handle end,
        fun(Handle) -> mozjs_nif:sm_stop(Handle) end,
        fun(Handle) ->
            [
                {"define fun1 with bindings in place",
                    ?_assertEqual(
                        ok,
                        js:define(
                            Handle,
                            <<"var c = 100;function constant_mult(x) { return x * c; }">>
                        )
                    )},
                {"eval fun1 using default val",
                    ?_assertEqual({ok, 200}, js:call(Handle, <<"constant_mult">>, [2]))},
                {"eval fun1 using other val",
                    ?_assertEqual(
                        {ok, 1000},
                        js:call(Handle, <<"constant_mult">>, [2], [{<<"c">>, 500}])
                    )},
                {"define fun2 with bindings",
                    ?_assertEqual(
                        ok,
                        js:define(
                            Handle,
                            <<"function constant_div(x) { return x / q; }">>,
                            [{<<"q">>, 2}]
                        )
                    )},
                {"eval fun2 using default val",
                    ?_assertEqual({ok, 5}, js:call(Handle, <<"constant_div">>, [10]))},
                {"eval fun2 using other val",
                    ?_assertEqual(
                        {ok, 3},
                        js:call(Handle, <<"constant_div">>, [9], [{<<"q">>, 3}])
                    )}
            ]
        end}.

charset_test_() ->
    %% Kanji character
    Kanji = <<123, 34, 116, 101, 120, 116, 34, 58, 34, 228, 188, 141, 34, 125, 10>>,
    {setup,
        fun() -> {ok, Handle} = mozjs_nif:sm_init(8, 8), Handle end,
        fun(Handle) -> mozjs_nif:sm_stop(Handle) end,
        fun(Handle) ->
            [
                {"Define fun",
                    ?_assertEqual(
                        ok, js:define(Handle, <<"function foo(x) { return x; }">>)
                    )},
                {"Check if this fun can return Kanji?",
                    ?_assertEqual({ok, Kanji}, js:call(Handle, <<"foo">>, [Kanji]))}
            ]
        end}.

json_test_() ->
    Map1 = #{<<"test">> => <<"1">>},
    Map2 = #{<<"test2">> => 2},
    [
        {"Check if we can parse back and forth strings",
            ?_assertEqual(Map1, jsx:decode(jsx:encode(Map1)))},
        {"Check if we can parse back and forth numbers",
            ?_assertEqual(Map2, jsx:decode(jsx:encode(Map2)))}
    ].

ejslog_test_() ->
    FileName = "./mozjs_ejslog_test.log",
    {setup,
        fun() ->
            _ = file:delete(FileName),
            {ok, Handle} = mozjs_nif:sm_init(8, 8),
            Handle
        end,
        fun(Handle) ->
            mozjs_nif:sm_stop(Handle),
            _ = file:delete(FileName)
        end,
        fun(Handle) ->
            [
                {"Call ejsLog",
                    ?_assertEqual(
                        {ok, true},
                        js_driver:eval_js(
                            Handle,
                            iolist_to_binary([<<"ejsLog('">>, FileName, <<"', 'Hello')">>])
                        )
                    )},
                {"Ensure ejsLog created log-file", ?_assert(filelib:is_file(FileName))}
            ]
        end}.

error_test_() ->
    {setup,
        fun() -> {ok, Handle} = mozjs_nif:sm_init(8, 8), Handle end,
        fun(Handle) -> mozjs_nif:sm_stop(Handle) end,
        fun(Handle) ->
            [
                {"Bad syntax",
                    ?_assert(
                        verify_error(
                            js:define(Handle, <<"function foo(x, y { return true; };">>)
                        )
                    )},

                %% The file name must outlive the compilation; if it is freed
                %% too early SpiderMonkey cannot describe the error and the
                %% generic "compilation failed" fallback is returned instead.
                {"Syntax error reports its real line number",
                    ?_assertMatch(
                        {error, #{<<"lineno">> := 3, <<"message">> := _}},
                        js:define(Handle, <<"var a = 1;\nvar b = 2;\nvar c = ;">>)
                    )},

                %% A throwing toString() leaves a pending exception behind.
                %% Report it (and clear it) instead of the generic
                %% "could not convert the result to a string" message.
                {"Throwing toString reports its own error",
                    ?_assertMatch(
                        {error, #{<<"message">> := <<"boom">>}},
                        decode_error(
                            mozjs_nif:sm_eval(
                                Handle,
                                <<"tos.js">>,
                                <<"var o = {toString: function() { throw new Error('boom'); }}; o;">>,
                                1
                            )
                        )
                    )},

                {"Define fun with arity 2...",
                    ?_assertEqual(
                        ok,
                        js:define(Handle, <<"function foo(x, y) { return true; };">>)
                    )},
                {"..but give it 2 args and extra comma (valid)",
                    ?_assertEqual({ok, true}, js:eval(Handle, <<"foo(100, 200, );">>))},
                {"..and give it 3 args (also valid)",
                    ?_assertEqual({ok, true}, js:eval(Handle, <<"foo(100, 200, 300);">>))},

                {"Define fun which throws error",
                    ?_assertEqual(
                        ok,
                        js:define(
                            Handle,
                            <<"function foo() { throw new Error(\"notfound\"); };">>
                        )
                    )},
                {"Check if this fun actually returns error?",
                    ?_assert(verify_error(js:call(Handle, <<"foo">>, [])))},

                {"Try to execute an empty string",
                    ?_assert(verify_error(js:call(Handle, <<>>, [])))},

                {"Call for non-existing fun",
                    ?_assert(verify_error(js:eval(Handle, <<"blah(\"wubba\");">>)))}
            ]
        end}.

%% Error payloads are JSON, so both message and source have to be escaped
%% before they are embedded. Messages routinely contain quotes, backslashes
%% and control characters, e.g. when a script throws a string.
error_json_escaping_test_() ->
    {setup,
        fun() -> {ok, Handle} = mozjs_nif:sm_init(8, 8), Handle end,
        fun(Handle) -> mozjs_nif:sm_stop(Handle) end,
        fun(Handle) ->
            [
                {"Thrown string with a double quote",
                    ?_assertEqual(
                        {error, #{
                            <<"lineno">> => 0,
                            <<"message">> => <<"a\"b">>,
                            <<"source">> => <<"<thrown>">>
                        }},
                        js:define(Handle, <<"throw \"a\\\"b\";">>)
                    )},
                {"Thrown string with a backslash",
                    ?_assertEqual(
                        {error, #{
                            <<"lineno">> => 0,
                            <<"message">> => <<"a\\b">>,
                            <<"source">> => <<"<thrown>">>
                        }},
                        js:define(Handle, <<"throw \"a\\\\b\";">>)
                    )},
                {"Thrown string with newline, tab and control character",
                    ?_assertEqual(
                        {error, #{
                            <<"lineno">> => 0,
                            <<"message">> => <<"a\nb\tc", 1, "d">>,
                            <<"source">> => <<"<thrown>">>
                        }},
                        js:define(Handle, <<"throw \"a\\nb\\tc\\u0001d\";">>)
                    )}
            ]
        end}.

%% Internal functions
%% @doc Decode the JSON error payload returned by the NIF.
decode_error({error, Json}) when is_binary(Json) ->
    {error, jsx:decode(Json)};
decode_error(Other) ->
    Other.

verify_error({error, #{<<"lineno">> := LineNo, <<"message">> := Msg, <<"source">> := Source}}) when
    is_number(LineNo), is_binary(Msg), is_binary(Source)
->
    true;
verify_error({error, Reason}) when is_atom(Reason) ->
    true;
verify_error(Error) ->
    %% Shouldn't normally happen.
    ?debugFmt("Error: ~p~n", [Error]),
    false.
