module Main exposing (main)

import Browser
import Html exposing (Html, a, button, div, footer, h1, header, input, label, li, main_, ol, option, p, select, span, strong, text)
import Html.Attributes exposing (attribute, class, disabled, href, rel, selected, step, target, type_, value)
import Html.Events exposing (onClick, onInput)
import Http
import Json.Decode as Decode exposing (Decoder)
import Url.Builder



-- MAIN


type alias Flags =
    { latitude : Float
    , longitude : Float
    , located : Bool
    }


main : Program Flags Model Msg
main =
    Browser.element
        { init = init
        , view = view
        , update = update
        , subscriptions = \_ -> Sub.none
        }



-- MODEL


type alias Filters =
    { minRating : Float
    , minPrice : Int
    , maxPrice : Int
    , radius : Int
    , minUserRatings : Int
    }


type alias Place =
    { name : String
    , rating : Maybe Float
    , userRatingCount : Int
    , priceLevel : Maybe Int
    , address : String
    , mapsUri : String
    , distance : Int
    }


type Results
    = NotStarted
    | Loading
    | Failed String
    | Loaded { places : List Place, complete : Bool }


type Sort
    = Nearest
    | BestRated
    | MostReviewed


type alias Model =
    { flags : Flags
    , filters : Filters
    , sort : Sort
    , results : Results
    }


init : Flags -> ( Model, Cmd Msg )
init flags =
    ( { flags = flags
      , filters = { minRating = 4, minPrice = 1, maxPrice = 2, radius = 1500, minUserRatings = 20 }
      , sort = Nearest
      , results = NotStarted
      }
    , Cmd.none
    )



-- UPDATE


type Msg
    = SetMinRating String
    | SetMinPrice String
    | SetMaxPrice String
    | SetRadius String
    | SetMinUserRatings String
    | SetSort String
    | Search
    | GotPlaces (Result Http.Error { places : List Place, complete : Bool })


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    let
        filters =
            model.filters

        setFilters f =
            ( { model | filters = f }, Cmd.none )
    in
    case msg of
        SetMinRating s ->
            setFilters { filters | minRating = Maybe.withDefault filters.minRating (String.toFloat s) }

        SetMinPrice s ->
            let
                price =
                    Maybe.withDefault filters.minPrice (String.toInt s)
            in
            setFilters { filters | minPrice = price, maxPrice = max price filters.maxPrice }

        SetMaxPrice s ->
            let
                price =
                    Maybe.withDefault filters.maxPrice (String.toInt s)
            in
            setFilters { filters | maxPrice = price, minPrice = min price filters.minPrice }

        SetRadius s ->
            setFilters { filters | radius = Maybe.withDefault filters.radius (String.toInt s) }

        SetMinUserRatings s ->
            setFilters { filters | minUserRatings = Maybe.withDefault filters.minUserRatings (String.toInt s) }

        SetSort s ->
            ( { model | sort = sortFromString s }, Cmd.none )

        Search ->
            ( { model | results = Loading }, search model )

        GotPlaces (Ok found) ->
            ( { model | results = Loaded found }, Cmd.none )

        GotPlaces (Err err) ->
            ( { model | results = Failed (errorMessage err) }, Cmd.none )


sortFromString : String -> Sort
sortFromString s =
    case s of
        "rating" ->
            BestRated

        "reviews" ->
            MostReviewed

        _ ->
            Nearest



-- HTTP


search : Model -> Cmd Msg
search { flags, filters } =
    Http.get
        { url =
            Url.Builder.absolute [ "api", "search" ]
                [ Url.Builder.string "lat" (String.fromFloat flags.latitude)
                , Url.Builder.string "lng" (String.fromFloat flags.longitude)
                , Url.Builder.int "radius" filters.radius
                , Url.Builder.string "minRating" (String.fromFloat filters.minRating)
                , Url.Builder.int "minPrice" filters.minPrice
                , Url.Builder.int "maxPrice" filters.maxPrice
                ]
        , expect = Http.expectStringResponse GotPlaces readResponse
        }


{-| The server sends `{ "error": "..." }` with a message worth showing.
-}
readResponse : Http.Response String -> Result Http.Error { places : List Place, complete : Bool }
readResponse response =
    case response of
        Http.GoodStatus_ _ body ->
            Decode.decodeString resultsDecoder body
                |> Result.mapError (Decode.errorToString >> Http.BadBody)

        Http.BadStatus_ meta body ->
            case Decode.decodeString (Decode.field "error" Decode.string) body of
                Ok message ->
                    Err (Http.BadBody message)

                Err _ ->
                    Err (Http.BadStatus meta.statusCode)

        Http.BadUrl_ url ->
            Err (Http.BadUrl url)

        Http.Timeout_ ->
            Err Http.Timeout

        Http.NetworkError_ ->
            Err Http.NetworkError


errorMessage : Http.Error -> String
errorMessage err =
    case err of
        Http.BadBody message ->
            message

        Http.BadStatus code ->
            "The server returned " ++ String.fromInt code ++ "."

        Http.Timeout ->
            "The search took too long."

        Http.NetworkError ->
            "Couldn't reach the server. Are you offline?"

        Http.BadUrl _ ->
            "Something went wrong."


resultsDecoder : Decoder { places : List Place, complete : Bool }
resultsDecoder =
    Decode.map2 (\places complete -> { places = places, complete = complete })
        (Decode.field "places" (Decode.list placeDecoder))
        (Decode.field "complete" Decode.bool)


placeDecoder : Decoder Place
placeDecoder =
    Decode.map7 Place
        (Decode.field "name" Decode.string)
        (Decode.field "rating" (Decode.nullable Decode.float))
        (Decode.field "userRatingCount" Decode.int)
        (Decode.field "priceLevel" (Decode.nullable Decode.int))
        (Decode.field "address" Decode.string)
        (Decode.field "mapsUri" Decode.string)
        (Decode.field "distance" Decode.int)



-- VIEW


view : Model -> Html Msg
view model =
    div [ class "app" ]
        [ header []
            [ h1 [] [ text "Find Cheap Restaurants" ]
            , p [] [ text "Good, cheap places to eat near you." ]
            ]
        , main_ []
            [ filtersView model
            , resultsView model
            ]
        , footer [] [ text "Restaurant data from Google Maps" ]
        ]


filtersView : Model -> Html Msg
filtersView { flags, filters, results } =
    div [ class "filters" ]
        [ slider "Rating at least"
            (stars filters.minRating)
            { min = 0, max = 4.5, step = 0.5, value = filters.minRating, onInput = SetMinRating }
        , div [ class "row" ]
            [ slider "From"
                (pounds filters.minPrice)
                { min = 1, max = 4, step = 1, value = toFloat filters.minPrice, onInput = SetMinPrice }
            , slider "To"
                (pounds filters.maxPrice)
                { min = 1, max = 4, step = 1, value = toFloat filters.maxPrice, onInput = SetMaxPrice }
            ]
        , slider "Within"
            (distanceText filters.radius)
            { min = 500, max = 20000, step = 500, value = toFloat filters.radius, onInput = SetRadius }
        , slider "Reviews at least"
            (String.fromInt filters.minUserRatings)
            { min = 0, max = 500, step = 10, value = toFloat filters.minUserRatings, onInput = SetMinUserRatings }
        , button [ class "search", onClick Search, disabled (results == Loading) ]
            [ text
                (if results == Loading then
                    "Searching…"

                 else
                    "Find restaurants"
                )
            ]
        , if flags.located then
            text ""

          else
            p [ class "note" ] [ text "Couldn't get your location, so this searches around Stoke Newington." ]
        ]


slider :
    String
    -> String
    -> { min : Float, max : Float, step : Float, value : Float, onInput : String -> Msg }
    -> Html Msg
slider name shown opts =
    label [ class "slider" ]
        [ span [ class "name" ] [ text name ]
        , input
            [ type_ "range"
            , Html.Attributes.min (String.fromFloat opts.min)
            , Html.Attributes.max (String.fromFloat opts.max)
            , step (String.fromFloat opts.step)
            , value (String.fromFloat opts.value)
            , onInput opts.onInput
            ]
            []
        , strong [] [ text shown ]
        ]


resultsView : Model -> Html Msg
resultsView model =
    case model.results of
        NotStarted ->
            text ""

        Loading ->
            p [ class "status" ] [ text "Searching…" ]

        Failed message ->
            p [ class "status error" ] [ text message ]

        Loaded { places, complete } ->
            let
                shown =
                    places
                        |> List.filter (\place -> place.userRatingCount >= model.filters.minUserRatings)
                        |> sortPlaces model.sort
            in
            div [ class "results" ]
                [ div [ class "summary" ]
                    [ p []
                        [ text (countText (List.length shown))
                        , if complete then
                            text ""

                          else
                            text ". There are a lot of places here, so some may be missing; try a smaller area"
                        ]
                    , label []
                        [ text "Sort by "
                        , select [ onInput SetSort ]
                            [ option [ value "nearest", selected (model.sort == Nearest) ] [ text "nearest" ]
                            , option [ value "rating", selected (model.sort == BestRated) ] [ text "best rated" ]
                            , option [ value "reviews", selected (model.sort == MostReviewed) ] [ text "most reviewed" ]
                            ]
                        ]
                    ]
                , ol [] (List.map placeView shown)
                ]


sortPlaces : Sort -> List Place -> List Place
sortPlaces sort places =
    case sort of
        Nearest ->
            List.sortBy .distance places

        BestRated ->
            List.sortBy (\place -> ( -(Maybe.withDefault 0 place.rating), -place.userRatingCount )) places

        MostReviewed ->
            List.sortBy (\place -> -place.userRatingCount) places


placeView : Place -> Html Msg
placeView place =
    li [ class "place" ]
        [ a [ class "name", href place.mapsUri, target "_blank", rel "noopener" ] [ text place.name ]
        , p [ class "details" ]
            [ span [ class "rating" ]
                [ text (Maybe.withDefault "–" (Maybe.map (\r -> "★ " ++ String.fromFloat r) place.rating)) ]
            , span [ attribute "aria-label" "reviews" ] [ text ("(" ++ String.fromInt place.userRatingCount ++ ")") ]
            , span [ class "price" ] [ text (Maybe.withDefault "" (Maybe.map pounds place.priceLevel)) ]
            , span [ class "distance" ] [ text (distanceText place.distance) ]
            ]
        , p [ class "address" ] [ text place.address ]
        ]


countText : Int -> String
countText n =
    if n == 1 then
        "1 place"

    else
        String.fromInt n ++ " places"


stars : Float -> String
stars rating =
    if rating == 0 then
        "any"

    else
        "★ " ++ String.fromFloat rating


pounds : Int -> String
pounds level =
    String.repeat level "£"


distanceText : Int -> String
distanceText metres =
    if metres < 1000 then
        String.fromInt metres ++ " m"

    else
        String.fromFloat (toFloat (round (toFloat metres / 100)) / 10) ++ " km"
