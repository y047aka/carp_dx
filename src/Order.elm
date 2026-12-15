module Order exposing (BaseOrderItem, Msg(..), Order, OrderItem, OrderItemContent(..), OrderItemId, StandaloneOrderItem, calculateTotal, emptyOrder, update)

import Menu exposing (MenuItem)
import Okonomiyaki exposing (Okonomiyaki)


-- 注文アイテムID（安定した一意識別子）
type alias OrderItemId =
    Int


-- 独立した商品（焼き物、飲み物）
type alias StandaloneOrderItem =
    { menuItem : MenuItem
    , quantity : Int
    }


-- お好み焼き注文アイテム（構成 + 枚数）
type alias BaseOrderItem =
    { okonomiyaki : Okonomiyaki
    , quantity : Int
    }


-- 注文アイテムの内容（Sum Type）
type OrderItemContent
    = BaseOrder BaseOrderItem
    | StandaloneOrder StandaloneOrderItem


-- 注文アイテム（ID + 内容）
type alias OrderItem =
    { id : OrderItemId
    , content : OrderItemContent
    }


-- 注文全体
type alias Order =
    { items : List OrderItem
    , nextId : OrderItemId
    }


-- 空の注文
emptyOrder : Order
emptyOrder =
    { items = []
    , nextId = 0
    }


-- Order に対する操作メッセージ
type Msg
    = AddBaseOrderItem BaseOrderItem
    | UpdateOkonomiyaki OrderItemId Okonomiyaki
    | AddStandaloneItem MenuItem
    | AddStandaloneItemWithQuantity MenuItem Int
    | SetStandaloneQuantity OrderItemId Int
    | IncrementQuantity OrderItemId
    | DecrementQuantity OrderItemId


-- Order を更新する
update : Msg -> Order -> Order
update msg order =
    case msg of
        AddBaseOrderItem baseOrderItem ->
            let
                existingItem =
                    order.items
                        |> List.filter
                            (\item ->
                                case item.content of
                                    BaseOrder existing ->
                                        existing.okonomiyaki == baseOrderItem.okonomiyaki

                                    _ ->
                                        False
                            )
                        |> List.head
            in
            case existingItem of
                Just existing ->
                    mapItemById existing.id
                        (\content ->
                            case content of
                                BaseOrder existing_ ->
                                    BaseOrder { existing_ | quantity = existing_.quantity + baseOrderItem.quantity }

                                _ ->
                                    content
                        )
                        order

                Nothing ->
                    { order
                        | items = order.items ++ [ { id = order.nextId, content = BaseOrder baseOrderItem } ]
                        , nextId = order.nextId + 1
                    }

        UpdateOkonomiyaki targetId newOkonomiyaki ->
            mapItemById targetId
                (\content ->
                    case content of
                        BaseOrder baseOrderItem ->
                            BaseOrder { baseOrderItem | okonomiyaki = newOkonomiyaki }

                        StandaloneOrder _ ->
                            content
                )
                order

        AddStandaloneItem menuItem ->
            let
                existingItem =
                    order.items
                        |> List.filter
                            (\item ->
                                case item.content of
                                    StandaloneOrder standaloneItem ->
                                        standaloneItem.menuItem.id == menuItem.id

                                    _ ->
                                        False
                            )
                        |> List.head
            in
            case existingItem of
                Just existing ->
                    mapItemById existing.id
                        (\content ->
                            case content of
                                StandaloneOrder standaloneItem ->
                                    StandaloneOrder { standaloneItem | quantity = standaloneItem.quantity + 1 }

                                _ ->
                                    content
                        )
                        order

                Nothing ->
                    { order
                        | items = order.items ++ [ { id = order.nextId, content = StandaloneOrder { menuItem = menuItem, quantity = 1 } } ]
                        , nextId = order.nextId + 1
                    }

        AddStandaloneItemWithQuantity menuItem quantity ->
            let
                existingItem =
                    order.items
                        |> List.filter
                            (\item ->
                                case item.content of
                                    StandaloneOrder standaloneItem ->
                                        standaloneItem.menuItem.id == menuItem.id

                                    _ ->
                                        False
                            )
                        |> List.head
            in
            case existingItem of
                Just existing ->
                    mapItemById existing.id
                        (\content ->
                            case content of
                                StandaloneOrder standaloneItem ->
                                    StandaloneOrder { standaloneItem | quantity = quantity }

                                _ ->
                                    content
                        )
                        order

                Nothing ->
                    { order
                        | items = order.items ++ [ { id = order.nextId, content = StandaloneOrder { menuItem = menuItem, quantity = quantity } } ]
                        , nextId = order.nextId + 1
                    }

        SetStandaloneQuantity targetId newQuantity ->
            filterMapItemById targetId
                (\content ->
                    case content of
                        StandaloneOrder standaloneItem ->
                            if newQuantity <= 0 then
                                Nothing

                            else
                                Just (StandaloneOrder { standaloneItem | quantity = newQuantity })

                        BaseOrder _ ->
                            Just content
                )
                order

        IncrementQuantity targetId ->
            mapItemById targetId
                (\content ->
                    case content of
                        BaseOrder baseOrderItem ->
                            BaseOrder { baseOrderItem | quantity = baseOrderItem.quantity + 1 }

                        StandaloneOrder standaloneItem ->
                            StandaloneOrder { standaloneItem | quantity = standaloneItem.quantity + 1 }
                )
                order

        DecrementQuantity targetId ->
            filterMapItemById targetId
                (\content ->
                    case content of
                        BaseOrder baseOrderItem ->
                            let
                                newQuantity =
                                    baseOrderItem.quantity - 1
                            in
                            if newQuantity <= 0 then
                                Nothing

                            else
                                Just (BaseOrder { baseOrderItem | quantity = newQuantity })

                        StandaloneOrder standaloneItem ->
                            let
                                newQuantity =
                                    standaloneItem.quantity - 1
                            in
                            if newQuantity <= 0 then
                                Nothing

                            else
                                Just (StandaloneOrder { standaloneItem | quantity = newQuantity })
                )
                order

-- IDで該当アイテムのcontentを変換する
mapItemById : OrderItemId -> (OrderItemContent -> OrderItemContent) -> Order -> Order
mapItemById targetId f order =
    { order
        | items =
            List.map
                (\item ->
                    if item.id == targetId then
                        { item | content = f item.content }

                    else
                        item
                )
                order.items
    }


-- IDで該当アイテムのcontentを変換する（Nothing を返したらそのアイテムを削除）
filterMapItemById : OrderItemId -> (OrderItemContent -> Maybe OrderItemContent) -> Order -> Order
filterMapItemById targetId f order =
    { order
        | items =
            List.filterMap
                (\item ->
                    if item.id == targetId then
                        f item.content |> Maybe.map (\c -> { item | content = c })

                    else
                        Just item
                )
                order.items
    }


-- 注文全体の合計金額
calculateTotal : Order -> Int
calculateTotal order =
    order.items
        |> List.map
            (\item ->
                case item.content of
                    BaseOrder baseOrderItem ->
                        Okonomiyaki.calculateTotal baseOrderItem.okonomiyaki * baseOrderItem.quantity

                    StandaloneOrder standaloneItem ->
                        Menu.priceOf standaloneItem.menuItem * standaloneItem.quantity
            )
        |> List.sum
