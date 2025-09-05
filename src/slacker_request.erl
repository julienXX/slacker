-module(slacker_request).

-export([send/2, send/3]).

-define(API_URL, "https://slack.com/api/").

%% @doc Sends a request to Slack API
send(Endpoint, Params) ->
    send(Endpoint, Params, []).

%% @doc Sends a request with optional parameters to Slack API
send(Endpoint, Params, Options) ->
%% Extract the token from the Params proplist.

    Token = proplists:get_value("token", Params, undefined),
    Bearer = <<"Bearer ">>,

    %% Create the headers proplist, check environment variable
    %% if its not token provided.
    Headers = case Token of
        undefined ->
            EnvToken = os:getenv("SLACK_TOKEN"),
            TokenBinary = binary:list_to_bin(EnvToken),
            [{<<"Authorization">> , <<Bearer/binary , TokenBinary/binary>> }];
        _ ->
            TokenBinary = binary:list_to_bin(Token),
            [{<<"Authorization">> , <<Bearer/binary, TokenBinary/binary>>}]
    end,

    %% Define the expected status codes. A successful GET request typically returns 200.
    ExpectedStatusCodes = [200],

    %% Filter out the token from URL parameters since it's in the Authorization header
    ParamsWithoutToken = proplists:delete("token", Params),

    %% Construct the URL with the given endpoint and parameters.
    URL = restc:construct_url(?API_URL, Endpoint, lists:append(ParamsWithoutToken, Options)),

    %% Call restc:request with the method, URL, and the new headers.
    restc:request(get, json, URL, ExpectedStatusCodes, Headers, []).
