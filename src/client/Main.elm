module Main exposing (main)

import Browser
import Html exposing (Html, a, button, div, footer, h1, h2, header, img, input, label, li, main_, ol, option, p, select, span, strong, text)
import Html.Attributes exposing (alt, attribute, class, classList, disabled, href, property, rel, selected, src, step, target, type_, value)
import Html.Events exposing (on, onClick, onInput)
import Http
import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode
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
    { id : String
    , name : String
    , rating : Maybe Float
    , userRatingCount : Int
    , priceLevel : Maybe Int
    , address : String
    , mapsUri : String
    , cuisine : String
    , openNow : Maybe Bool
    , distance : Int
    , location : Location
    }


type alias Location =
    { latitude : Float
    , longitude : Float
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


type Tab
    = ListTab
    | MapTab


type alias Model =
    { flags : Flags
    , filters : Filters
    , sort : Sort
    , tab : Tab
    , results : Results

    -- True once the map has been dragged away from the last search.
    , moved : Bool
    , filtersOpen : Bool
    , openNowOnly : Bool
    }


init : Flags -> ( Model, Cmd Msg )
init flags =
    ( { flags = flags
      , filters = { minRating = 4, minPrice = 1, maxPrice = 2, radius = 1500, minUserRatings = 20 }
      , sort = Nearest
      , tab = ListTab
      , results = NotStarted
      , moved = False
      , filtersOpen = True
      , openNowOnly = False
      }
    , Cmd.none
    )



-- UPDATE


type Msg
    = SetMinRating Float
    | TogglePrice Int
    | SetRadius String
    | SetMinUserRatings Int
    | ToggleOpenNow
    | ToggleFilters
    | SetSort String
    | ShowTab Tab
    | MovedMap Location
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
        SetMinRating rating ->
            setFilters { filters | minRating = rating }

        TogglePrice level ->
            setFilters (togglePrice level filters)

        SetRadius s ->
            setFilters { filters | radius = Maybe.withDefault filters.radius (String.toInt s) }

        SetMinUserRatings n ->
            setFilters { filters | minUserRatings = n }

        ToggleOpenNow ->
            ( { model | openNowOnly = not model.openNowOnly }, Cmd.none )

        ToggleFilters ->
            ( { model | filtersOpen = not model.filtersOpen }, Cmd.none )

        SetSort s ->
            ( { model | sort = sortFromString s }, Cmd.none )

        ShowTab tab ->
            ( { model | tab = tab }, Cmd.none )

        MovedMap { latitude, longitude } ->
            let
                flags =
                    model.flags
            in
            ( { model
                | flags = { flags | latitude = latitude, longitude = longitude, located = True }
                , moved = True
              }
            , Cmd.none
            )

        Search ->
            ( { model | results = Loading, moved = False }, search model )

        GotPlaces (Ok found) ->
            ( { model | results = Loaded found, filtersOpen = False }, Cmd.none )

        GotPlaces (Err err) ->
            ( { model | results = Failed (errorMessage err) }, Cmd.none )


{-| The price chips pick a range. Clicking outside the range stretches it to
reach; clicking either end of it shrinks it; clicking inside it ends it there.
-}
togglePrice : Int -> Filters -> Filters
togglePrice level filters =
    if level < filters.minPrice then
        { filters | minPrice = level }

    else if level > filters.maxPrice then
        { filters | maxPrice = level }

    else if filters.minPrice == filters.maxPrice then
        filters

    else if level == filters.minPrice then
        { filters | minPrice = level + 1 }

    else if level == filters.maxPrice then
        { filters | maxPrice = level - 1 }

    else
        { filters | maxPrice = level }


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
    Decode.succeed Place
        |> field "id" Decode.string
        |> field "name" Decode.string
        |> field "rating" (Decode.nullable Decode.float)
        |> field "userRatingCount" Decode.int
        |> field "priceLevel" (Decode.nullable Decode.int)
        |> field "address" Decode.string
        |> field "mapsUri" Decode.string
        |> field "cuisine" Decode.string
        |> field "openNow" (Decode.nullable Decode.bool)
        |> field "distance" Decode.int
        |> field "location" locationDecoder


field : String -> Decoder a -> Decoder (a -> b) -> Decoder b
field name decoder =
    Decode.map2 (|>) (Decode.field name decoder)


locationDecoder : Decoder Location
locationDecoder =
    Decode.map2 Location
        (Decode.field "latitude" Decode.float)
        (Decode.field "longitude" Decode.float)


encodeLocation : Location -> Encode.Value
encodeLocation { latitude, longitude } =
    Encode.object
        [ ( "latitude", Encode.float latitude )
        , ( "longitude", Encode.float longitude )
        ]


encodePlace : Place -> Encode.Value
encodePlace place =
    Encode.object
        [ ( "id", Encode.string place.id )
        , ( "name", Encode.string place.name )
        , ( "rating", Maybe.withDefault Encode.null (Maybe.map Encode.float place.rating) )
        , ( "userRatingCount", Encode.int place.userRatingCount )
        , ( "priceLevel", Maybe.withDefault Encode.null (Maybe.map Encode.int place.priceLevel) )
        , ( "address", Encode.string place.address )
        , ( "mapsUri", Encode.string place.mapsUri )
        , ( "cuisine", Encode.string place.cuisine )
        , ( "location", encodeLocation place.location )
        ]



-- VIEW


view : Model -> Html Msg
view model =
    div [ class "app" ]
        [ header []
            [ img [ class "logo", src "/logo.svg", alt "" ] []
            , div []
                [ h1 [] [ text "Find Cheap Restaurants" ]
                , p [] [ text "Good, cheap places to eat near you" ]
                ]
            ]
        , main_ []
            [ if model.filtersOpen then
                filtersView model

              else
                filtersSummary model
            , resultsView model
            ]
        , footer [] [ text "Restaurant data from Google Maps" ]
        ]



-- FILTERS


filtersView : Model -> Html Msg
filtersView model =
    let
        filters =
            model.filters
    in
    div [ class "card filters" ]
        [ fieldset "Rating"
            [ chips (\r -> filters.minRating == r)
                SetMinRating
                [ ( 0, "Any" ), ( 3.5, "3.5+" ), ( 4, "4+" ), ( 4.5, "4.5+" ) ]
            ]
        , fieldset "Price"
            [ chips (\l -> l >= filters.minPrice && l <= filters.maxPrice)
                TogglePrice
                (List.map (\l -> ( l, pounds l )) [ 1, 2, 3, 4 ])
            ]
        , fieldset "Distance"
            [ label [ class "range" ]
                [ input
                    [ type_ "range"
                    , Html.Attributes.min "500"
                    , Html.Attributes.max "20000"
                    , step "500"
                    , value (String.fromInt filters.radius)
                    , onInput SetRadius
                    , attribute "aria-label" "Distance"
                    ]
                    []
                , strong [] [ text (distanceText filters.radius) ]
                ]
            ]
        , fieldset "Reviews"
            [ chips (\n -> filters.minUserRatings == n)
                SetMinUserRatings
                [ ( 0, "Any" ), ( 20, "20+" ), ( 100, "100+" ), ( 500, "500+" ) ]
            ]
        , fieldset "Open"
            [ chips (\o -> model.openNowOnly == o)
                (\_ -> ToggleOpenNow)
                [ ( False, "Any time" ), ( True, "Open now" ) ]
            ]
        , button [ class "primary", onClick Search, disabled (model.results == Loading) ]
            [ text
                (if model.results == Loading then
                    "Searching…"

                 else
                    "Find restaurants " ++ whereText model
                )
            ]
        ]


whereText : Model -> String
whereText model =
    if model.moved then
        "in this area"

    else if model.flags.located then
        "near me"

    else
        "near Stoke Newington"


fieldset : String -> List (Html Msg) -> Html Msg
fieldset name content =
    div [ class "field" ]
        (h2 [] [ text name ] :: content)


chips : (a -> Bool) -> (a -> Msg) -> List ( a, String ) -> Html Msg
chips isOn toMsg options =
    div [ class "chips" ]
        (List.map
            (\( v, name ) ->
                button
                    [ classList [ ( "chip", True ), ( "on", isOn v ) ]
                    , onClick (toMsg v)
                    , attribute "aria-pressed" (boolText (isOn v))
                    ]
                    [ text name ]
            )
            options
        )


filtersSummary : Model -> Html Msg
filtersSummary { filters, openNowOnly } =
    button [ class "card summary-bar", onClick ToggleFilters, attribute "aria-expanded" "false" ]
        [ span [ class "bits" ]
            (List.map (\bit -> span [] [ text bit ])
                (List.filterMap identity
                    [ if filters.minRating > 0 then
                        Just ("★ " ++ String.fromFloat filters.minRating ++ "+")

                      else
                        Nothing
                    , Just (priceRangeText filters)
                    , Just (distanceText filters.radius)
                    , if filters.minUserRatings > 0 then
                        Just (String.fromInt filters.minUserRatings ++ "+ reviews")

                      else
                        Nothing
                    , if openNowOnly then
                        Just "Open now"

                      else
                        Nothing
                    ]
                )
            )
        , span [ class "change" ] [ text "Change" ]
        ]


priceRangeText : Filters -> String
priceRangeText filters =
    if filters.minPrice == filters.maxPrice then
        pounds filters.minPrice

    else
        pounds filters.minPrice ++ "–" ++ pounds filters.maxPrice



-- RESULTS


resultsView : Model -> Html Msg
resultsView model =
    let
        places =
            shownPlaces model
    in
    div [ class "results" ]
        [ div [ class "toolbar" ]
            [ div [ class "tabs" ]
                [ tabButton model.tab ListTab "List"
                , tabButton model.tab MapTab "Map"
                ]
            , if model.tab == ListTab && isLoaded model.results then
                label [ class "sort" ]
                    [ span [] [ text "Sort" ]
                    , select [ onInput SetSort ]
                        [ option [ value "nearest", selected (model.sort == Nearest) ] [ text "Nearest" ]
                        , option [ value "rating", selected (model.sort == BestRated) ] [ text "Best rated" ]
                        , option [ value "reviews", selected (model.sort == MostReviewed) ] [ text "Most reviewed" ]
                        ]
                    ]

              else
                text ""
            ]
        , statusView model places
        , case model.tab of
            ListTab ->
                if model.results == Loading then
                    ol [ class "places" ] (List.repeat 4 skeleton)

                else
                    ol [ class "places" ] (List.map placeView places)

            MapTab ->
                mapView model places
        ]


isLoaded : Results -> Bool
isLoaded results =
    case results of
        Loaded _ ->
            True

        _ ->
            False


tabButton : Tab -> Tab -> String -> Html Msg
tabButton current tab name =
    button
        [ classList [ ( "tab", True ), ( "on", current == tab ) ]
        , onClick (ShowTab tab)
        , attribute "aria-pressed" (boolText (current == tab))
        ]
        [ text name ]


shownPlaces : Model -> List Place
shownPlaces model =
    case model.results of
        Loaded { places } ->
            places
                |> List.filter (\place -> place.userRatingCount >= model.filters.minUserRatings)
                |> List.filter (\place -> not model.openNowOnly || place.openNow == Just True)
                |> sortPlaces model.sort

        _ ->
            []


statusView : Model -> List Place -> Html Msg
statusView model places =
    case model.results of
        NotStarted ->
            p [ class "status" ] [ text "Pick what you're after, then find restaurants. Drag the map to search somewhere else." ]

        Loading ->
            text ""

        Failed message ->
            p [ class "status error" ] [ text message ]

        Loaded { complete } ->
            p [ class "status" ]
                [ strong [] [ text (countText (List.length places)) ]
                , text
                    (if List.isEmpty places then
                        ". Try a lower rating, more prices or a bigger area."

                     else if complete then
                        ""

                     else
                        ". This area is busy, so some may be missing. Try a smaller one."
                    )
                ]


mapView : Model -> List Place -> Html Msg
mapView model places =
    div [ class "map" ]
        [ Html.node "places-map"
            [ property "centre" (encodeLocation { latitude = model.flags.latitude, longitude = model.flags.longitude })
            , property "radius" (Encode.int model.filters.radius)
            , property "places" (Encode.list encodePlace places)
            , on "centrechange" (Decode.map MovedMap (Decode.field "detail" locationDecoder))
            ]
            []
        , if model.moved && model.results /= Loading then
            button [ class "search-here", onClick Search ] [ text "Search this area" ]

          else
            text ""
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
    li []
        [ a [ class "card place", href place.mapsUri, target "_blank", rel "noopener" ]
            [ div [ class "top" ]
                [ span [ class "name" ] [ text place.name ]
                , case place.rating of
                    Just rating ->
                        span [ class "rating" ] [ text ("★ " ++ String.fromFloat rating) ]

                    Nothing ->
                        text ""
                ]
            , p [ class "meta" ]
                (List.intersperse (span [ class "dot" ] [ text "·" ])
                    (List.filterMap identity
                        [ if String.isEmpty place.cuisine then
                            Nothing

                          else
                            Just (span [] [ text place.cuisine ])
                        , Maybe.map (\l -> span [ class "price" ] [ text (pounds l) ]) place.priceLevel
                        , Just (span [] [ text (thousands place.userRatingCount ++ " reviews") ])
                        ]
                    )
                )
            , div [ class "bottom" ]
                [ span [ class "address" ] [ text place.address ]
                , case place.openNow of
                    Just True ->
                        span [ class "badge open" ] [ text "Open" ]

                    Just False ->
                        span [ class "badge closed" ] [ text "Closed" ]

                    Nothing ->
                        text ""
                , span [ class "distance" ] [ text (walkText place.distance) ]
                ]
            ]
        ]


skeleton : Html Msg
skeleton =
    li [ attribute "aria-hidden" "true" ]
        [ div [ class "card place skeleton" ]
            [ span [ class "bar wide" ] []
            , span [ class "bar" ] []
            , span [ class "bar narrow" ] []
            ]
        ]



-- TEXT


boolText : Bool -> String
boolText b =
    if b then
        "true"

    else
        "false"


countText : Int -> String
countText n =
    if n == 1 then
        "1 place"

    else
        thousands n ++ " places"


thousands : Int -> String
thousands n =
    if n >= 1000 then
        thousands (n // 1000) ++ "," ++ String.padLeft 3 '0' (String.fromInt (modBy 1000 n))

    else
        String.fromInt n


pounds : Int -> String
pounds level =
    String.repeat level "£"


distanceText : Int -> String
distanceText metres =
    if metres < 1000 then
        String.fromInt metres ++ " m"

    else
        String.fromFloat (toFloat (round (toFloat metres / 100)) / 10) ++ " km"


{-| Walking time at about 80 metres a minute, for places a walk away.
-}
walkText : Int -> String
walkText metres =
    if metres <= 2500 then
        String.fromInt (max 1 (round (toFloat metres / 80))) ++ " min walk"

    else
        distanceText metres
