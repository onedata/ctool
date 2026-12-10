%%%-------------------------------------------------------------------
%%% This file has been automatically generated - DO NOT EDIT!!!
%%%
%%% @copyright (C) 2025 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% This module implements od_error for 'od_error_internal_server_error'.
%%% @end
%%%-------------------------------------------------------------------
-module(od_error_internal_server_error).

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
to_json(?ERR_INTERNAL_SERVER_ERROR(ErrorCtx, Reference)) ->
    ReferenceJson = utils:undefined_to_null(Reference),

    #{
        <<"id">> => ?ERR_INTERNAL_SERVER_ERROR_ID,
        <<"ctx">> => od_error:ctx_to_json(ErrorCtx),
        <<"details">> => #{
            <<"reference">> => ReferenceJson
        },
        <<"description">> => od_error:format_description(
            "The server encountered an unexpected error while processing the request (reference \"~ts\").",
            [ReferenceJson]
        ),
        <<"hint">> => <<"If the problem persists, contact the site's administrators and cite the reference.">>
    }.


-spec from_json(json_utils:json_map()) -> t().
from_json(OdErrorJson = #{<<"id">> := ?ERR_INTERNAL_SERVER_ERROR_ID}) ->
    ErrorCtxJson = maps:get(<<"ctx">>, OdErrorJson, #{}),
    ErrorCtx = od_error:ctx_from_json(ErrorCtxJson),

    DetailsJson = maps:get(<<"details">>, OdErrorJson, #{}),

    Reference = utils:null_to_undefined(maps:get(<<"reference">>, DetailsJson, null)),

    ?ERR_INTERNAL_SERVER_ERROR(ErrorCtx, Reference).


-spec to_http_code(t()) -> ?HTTP_500_INTERNAL_SERVER_ERROR.
to_http_code(_) ->
    ?HTTP_500_INTERNAL_SERVER_ERROR.


-spec to_errno(t()) -> {true, od_error:errno()}.
to_errno(_) ->
    {true, ?EAGAIN}.
