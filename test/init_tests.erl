%% SPDX-FileCopyrightText: 2020-2026 Peter Lemenkov <lemenkov@gmail.com>
%% SPDX-License-Identifier: Apache-2.0

-module(init_tests).

-include_lib("eunit/include/eunit.hrl").

%% Heap sizes are given in MiB and converted to a byte count that has to fit
%% the uint32_t SpiderMonkey uses for the GC cap. 4096 MiB used to wrap to
%% zero, which silently disabled the cap instead of failing.
heap_size_overflow_test_() ->
    ?_assertError(badarg, mozjs_nif:sm_init(8, 4096)).

%% 4095 MiB is the largest heap size that still fits.
heap_size_upper_bound_test_() ->
    {setup, fun() -> mozjs_nif:sm_init(8, 4095) end,
        fun({ok, Handle}) -> mozjs_nif:sm_stop(Handle) end, fun({ok, Handle}) ->
            ?_assert(is_reference(Handle))
        end}.

%% Non-integers and negatives are rejected rather than silently truncated.
invalid_arguments_test_() ->
    [
        ?_assertError(badarg, mozjs_nif:sm_init(-8, 8)),
        ?_assertError(badarg, mozjs_nif:sm_init(8, -8)),
        ?_assertError(badarg, mozjs_nif:sm_init(8, not_a_number)),
        %% A zero heap size crashes SpiderMonkey, so it must not be accepted.
        ?_assertError(badarg, mozjs_nif:sm_init(8, 0))
    ].
