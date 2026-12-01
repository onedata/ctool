%%%-------------------------------------------------------------------
%%% This file has been automatically generated - DO NOT EDIT!!!
%%%
%%% @copyright (C) 2025 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% This module implements od_error for 'od_error_posix'.
%%% @end
%%%-------------------------------------------------------------------
-module(od_error_posix).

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
to_json(?ERR_POSIX(ErrorCtx, Errno)) ->
    ErrnoJson = case errors:is_posix_code(Errno) of
        true -> erlang:atom_to_binary(Errno, utf8);
        false -> error({not_a_posix_code, Errno})
    end,

    #{
        <<"id">> => ?ERR_POSIX_ID,
        <<"ctx">> => od_error:ctx_to_json(ErrorCtx),
        <<"details">> => #{
            <<"errno">> => ErrnoJson
        },
        <<"description">> => od_error:format_description(
            "The operation failed with the POSIX error \"~ts\".",
            [ErrnoJson]
        )
    }.


-spec from_json(json_utils:json_map()) -> t().
from_json(OdErrorJson = #{<<"id">> := ?ERR_POSIX_ID}) ->
    ErrorCtxJson = maps:get(<<"ctx">>, OdErrorJson, #{}),
    ErrorCtx = od_error:ctx_from_json(ErrorCtxJson),

    DetailsJson = maps:get(<<"details">>, OdErrorJson),

    ErrnoJson = maps:get(<<"errno">>, DetailsJson),
    Errno = case errors:is_posix_code(erlang:binary_to_existing_atom(ErrnoJson, utf8)) of
        true -> erlang:binary_to_existing_atom(ErrnoJson, utf8)
    end,

    ?ERR_POSIX(ErrorCtx, Errno).


-spec to_http_code(t()) -> od_error:http_code().
to_http_code(?ERR_POSIX(?ENOENT)) -> ?HTTP_404_NOT_FOUND;
to_http_code(?ERR_POSIX(?ENODATA)) -> ?HTTP_404_NOT_FOUND;

to_http_code(?ERR_POSIX(?EACCES)) -> ?HTTP_403_FORBIDDEN;
to_http_code(?ERR_POSIX(?EPERM)) -> ?HTTP_403_FORBIDDEN;
to_http_code(?ERR_POSIX(?EROFS)) -> ?HTTP_403_FORBIDDEN;

to_http_code(?ERR_POSIX(?EEXIST)) -> ?HTTP_409_CONFLICT;
to_http_code(?ERR_POSIX(?ENOTEMPTY)) -> ?HTTP_409_CONFLICT;
to_http_code(?ERR_POSIX(?EBUSY)) -> ?HTTP_409_CONFLICT;
to_http_code(?ERR_POSIX(?EINPROGRESS)) -> ?HTTP_409_CONFLICT;
to_http_code(?ERR_POSIX(?ECANCELED)) -> ?HTTP_409_CONFLICT;
to_http_code(?ERR_POSIX(?ENOTDIR)) -> ?HTTP_409_CONFLICT;
to_http_code(?ERR_POSIX(?EISDIR)) -> ?HTTP_409_CONFLICT;
to_http_code(?ERR_POSIX(?EMLINK)) -> ?HTTP_409_CONFLICT;
to_http_code(?ERR_POSIX(?ELOOP)) -> ?HTTP_409_CONFLICT;

to_http_code(?ERR_POSIX(?ENOTSUP)) -> ?HTTP_501_NOT_IMPLEMENTED;
to_http_code(?ERR_POSIX(?EOPNOTSUPP)) -> ?HTTP_501_NOT_IMPLEMENTED;
to_http_code(?ERR_POSIX(?ENOSYS)) -> ?HTTP_501_NOT_IMPLEMENTED;

to_http_code(?ERR_POSIX(?ENOSPC)) -> ?HTTP_507_INSUFFICIENT_STORAGE;
to_http_code(?ERR_POSIX(?EDQUOT)) -> ?HTTP_507_INSUFFICIENT_STORAGE;

to_http_code(?ERR_POSIX(?EAGAIN)) -> ?HTTP_503_SERVICE_UNAVAILABLE;
to_http_code(?ERR_POSIX(?EWOULDBLOCK)) -> ?HTTP_503_SERVICE_UNAVAILABLE;
to_http_code(?ERR_POSIX(?ETIMEDOUT)) -> ?HTTP_503_SERVICE_UNAVAILABLE;
to_http_code(?ERR_POSIX(?ENETUNREACH)) -> ?HTTP_503_SERVICE_UNAVAILABLE;
to_http_code(?ERR_POSIX(?ENETDOWN)) -> ?HTTP_503_SERVICE_UNAVAILABLE;
to_http_code(?ERR_POSIX(?EHOSTUNREACH)) -> ?HTTP_503_SERVICE_UNAVAILABLE;
to_http_code(?ERR_POSIX(?ECONNREFUSED)) -> ?HTTP_503_SERVICE_UNAVAILABLE;
to_http_code(?ERR_POSIX(?ECONNRESET)) -> ?HTTP_503_SERVICE_UNAVAILABLE;
to_http_code(?ERR_POSIX(?ENOTCONN)) -> ?HTTP_503_SERVICE_UNAVAILABLE;
to_http_code(?ERR_POSIX(?EKEYEXPIRED)) -> ?HTTP_503_SERVICE_UNAVAILABLE;
to_http_code(?ERR_POSIX(?EHOSTDOWN)) -> ?HTTP_503_SERVICE_UNAVAILABLE;
to_http_code(?ERR_POSIX(?ENONET)) -> ?HTTP_503_SERVICE_UNAVAILABLE;
to_http_code(?ERR_POSIX(?ESHUTDOWN)) -> ?HTTP_503_SERVICE_UNAVAILABLE;
to_http_code(?ERR_POSIX(?ECOMM)) -> ?HTTP_503_SERVICE_UNAVAILABLE;
to_http_code(?ERR_POSIX(?ENOMEM)) -> ?HTTP_503_SERVICE_UNAVAILABLE;
to_http_code(?ERR_POSIX(?EMFILE)) -> ?HTTP_503_SERVICE_UNAVAILABLE;
to_http_code(?ERR_POSIX(?ENFILE)) -> ?HTTP_503_SERVICE_UNAVAILABLE;
to_http_code(?ERR_POSIX(?ENOBUFS)) -> ?HTTP_503_SERVICE_UNAVAILABLE;
to_http_code(?ERR_POSIX(?ENXIO)) -> ?HTTP_503_SERVICE_UNAVAILABLE;

to_http_code(?ERR_POSIX(?EIO)) -> ?HTTP_500_INTERNAL_SERVER_ERROR;
to_http_code(?ERR_POSIX(?EREMOTEIO)) -> ?HTTP_500_INTERNAL_SERVER_ERROR;
to_http_code(?ERR_POSIX(?EUCLEAN)) -> ?HTTP_500_INTERNAL_SERVER_ERROR;
to_http_code(?ERR_POSIX(?EHWPOISON)) -> ?HTTP_500_INTERNAL_SERVER_ERROR;
to_http_code(?ERR_POSIX(?ESTALE)) -> ?HTTP_500_INTERNAL_SERVER_ERROR;
to_http_code(?ERR_POSIX(?ENOKEY)) -> ?HTTP_500_INTERNAL_SERVER_ERROR;
to_http_code(?ERR_POSIX(?EKEYREVOKED)) -> ?HTTP_500_INTERNAL_SERVER_ERROR;
to_http_code(?ERR_POSIX(?EKEYREJECTED)) -> ?HTTP_500_INTERNAL_SERVER_ERROR;
to_http_code(?ERR_POSIX(?ENOMEDIUM)) -> ?HTTP_500_INTERNAL_SERVER_ERROR;
to_http_code(?ERR_POSIX(?EMEDIUMTYPE)) -> ?HTTP_500_INTERNAL_SERVER_ERROR;
to_http_code(?ERR_POSIX(?EBADF)) -> ?HTTP_500_INTERNAL_SERVER_ERROR;

to_http_code(?ERR_POSIX(_)) -> ?HTTP_400_BAD_REQUEST.



-spec to_errno(t()) -> {true, od_error:errno()}.
to_errno(?ERR_POSIX(Errno)) ->
    {true, Errno}.
