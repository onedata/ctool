%%%-------------------------------------------------------------------
%%% This file has been automatically generated - DO NOT EDIT!!!
%%%
%%% @copyright (C) 2025 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% This module implements od_error for 'od_error_subdomain_delegation_not_supported'.
%%% @end
%%%-------------------------------------------------------------------
-module(od_error_subdomain_delegation_not_supported).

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
to_json(?ERR_SUBDOMAIN_DELEGATION_NOT_SUPPORTED(ErrorCtx)) ->
    #{
        <<"id">> => ?ERR_SUBDOMAIN_DELEGATION_NOT_SUPPORTED_ID,
        <<"ctx">> => od_error:ctx_to_json(ErrorCtx),
        <<"description">> => <<"Cannot perform the operation because this Onezone service does not support subdomain delegation.">>,
        <<"hint">> => <<"Ask the Onezone administrators to enable subdomain delegation in the Onezone panel, or register with your own domain.">>
    }.


-spec from_json(json_utils:json_map()) -> t().
from_json(OdErrorJson = #{<<"id">> := ?ERR_SUBDOMAIN_DELEGATION_NOT_SUPPORTED_ID}) ->
    ErrorCtxJson = maps:get(<<"ctx">>, OdErrorJson, #{}),
    ErrorCtx = od_error:ctx_from_json(ErrorCtxJson),
    ?ERR_SUBDOMAIN_DELEGATION_NOT_SUPPORTED(ErrorCtx).


-spec to_http_code(t()) -> ?HTTP_501_NOT_IMPLEMENTED.
to_http_code(_) ->
    ?HTTP_501_NOT_IMPLEMENTED.


-spec to_errno(t()) -> {true, od_error:errno()}.
to_errno(_) ->
    {true, ?ENOTSUP}.
