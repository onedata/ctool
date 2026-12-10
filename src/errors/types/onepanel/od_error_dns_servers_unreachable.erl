%%%-------------------------------------------------------------------
%%% This file has been automatically generated - DO NOT EDIT!!!
%%%
%%% @copyright (C) 2025 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% This module implements od_error for 'od_error_dns_servers_unreachable'.
%%% @end
%%%-------------------------------------------------------------------
-module(od_error_dns_servers_unreachable).

-behaviour(od_error).

-include("errors.hrl").
-include("http/codes.hrl").


-type t() :: {error, #od_error{type :: ?MODULE}}.

-export_type([t/0]).

%% od_error callbacks
-export([to_json/1, from_json/1, to_http_code/1, to_errno/1]).


%%%===================================================================
%%% od_error callbacks
%%%===================================================================


-spec to_json(t()) -> json_utils:json_map().
to_json(?ERR_DNS_SERVERS_UNREACHABLE(ErrorCtx, Servers)) ->
    ServersJson = lists:map(fun(Element) ->
        case Element of
            default -> <<"system defaults">>;
            _ -> element(2, {ok, _} = ip_utils:to_binary(Element))
        end
    end, Servers),
    ServersPrint = od_error:format_csv(ServersJson),

    #{
        <<"id">> => ?ERR_DNS_SERVERS_UNREACHABLE_ID,
        <<"ctx">> => od_error:ctx_to_json(ErrorCtx),
        <<"details">> => #{
            <<"servers">> => ServersJson
        },
        <<"description">> => od_error:format_description(
            "Could not query any of the DNS servers ~ts.",
            [ServersPrint]
        ),
        <<"hint">> => <<"Retry the request later.">>
    }.


-spec from_json(json_utils:json_map()) -> t().
from_json(OdErrorJson = #{<<"id">> := ?ERR_DNS_SERVERS_UNREACHABLE_ID}) ->
    ErrorCtxJson = maps:get(<<"ctx">>, OdErrorJson, #{}),
    ErrorCtx = od_error:ctx_from_json(ErrorCtxJson),

    DetailsJson = maps:get(<<"details">>, OdErrorJson),

    ServersJson = maps:get(<<"servers">>, DetailsJson),
    Servers = lists:map(fun(Element) ->
        case Element of
            <<"system defaults">> -> default;
            _ -> element(2, {ok, _} = ip_utils:to_ip4_address(Element))
        end
    end, ServersJson),

    ?ERR_DNS_SERVERS_UNREACHABLE(ErrorCtx, Servers).


-spec to_http_code(t()) -> ?HTTP_503_SERVICE_UNAVAILABLE.
to_http_code(_) ->
    ?HTTP_503_SERVICE_UNAVAILABLE.


-spec to_errno(t()) -> {true, od_error:errno()}.
to_errno(_) ->
    {true, ?EAGAIN}.
