module OrderTest exposing (suite)

import Expect
import Menu exposing (MenuCategory(..), Price(..))
import Okonomiyaki
import Order exposing (OrderItemContent(..))
import Test exposing (..)


suite : Test
suite =
    describe "Order"
        [ describe "注文全体の合計計算"
            [ test "空の注文は0円" <|
                \_ ->
                    Order.emptyOrder
                        |> Order.calculateTotal
                        |> Expect.equal 0
            , test "お好み焼き1つの注文" <|
                \_ ->
                    Order.emptyOrder
                        |> Order.update (Order.AddBaseOrderItem { okonomiyaki = Okonomiyaki.init Okonomiyaki.YasaiIri, quantity = 1 })
                        |> Order.calculateTotal
                        |> Expect.equal 1000
            , test "独立商品（焼き物）1つの注文" <|
                \_ ->
                    Order.emptyOrder
                        |> Order.update (Order.AddStandaloneItem kaki)
                        |> Order.calculateTotal
                        |> Expect.equal 1500
            , test "独立商品（飲み物）2つの注文" <|
                \_ ->
                    Order.emptyOrder
                        |> Order.update (Order.AddStandaloneItem beer)
                        |> Order.update (Order.AddStandaloneItem beer)
                        |> Order.calculateTotal
                        |> Expect.equal 1400
            , test "お好み焼き + 麺の注文" <|
                \_ ->
                    let
                        okonomiyaki =
                            Okonomiyaki.init Okonomiyaki.YasaiIri
                                |> Okonomiyaki.update (Okonomiyaki.SelectNoodleKind Okonomiyaki.Soba)
                    in
                    Order.emptyOrder
                        |> Order.update (Order.AddBaseOrderItem { okonomiyaki = okonomiyaki, quantity = 1 })
                        |> Order.calculateTotal
                        -- 1000 + (100 + 100×2)（1玉） = 1300
                        |> Expect.equal 1300
            , test "お好み焼き + トッピングの注文" <|
                \_ ->
                    let
                        okonomiyaki =
                            Okonomiyaki.init Okonomiyaki.YasaiIri
                                |> Okonomiyaki.update (Okonomiyaki.ToggleTopping Okonomiyaki.toppingIkaten)
                    in
                    Order.emptyOrder
                        |> Order.update (Order.AddBaseOrderItem { okonomiyaki = okonomiyaki, quantity = 1 })
                        |> Order.calculateTotal
                        |> Expect.equal 1250
            , test "複雑な注文の合計" <|
                \_ ->
                    let
                        okonomiyaki =
                            Okonomiyaki.init Okonomiyaki.YasaiIri
                                |> Okonomiyaki.update (Okonomiyaki.SelectNoodleKind Okonomiyaki.Soba)
                                |> Okonomiyaki.update (Okonomiyaki.ToggleTopping Okonomiyaki.toppingIkaten)
                                |> Okonomiyaki.update (Okonomiyaki.ToggleTopping Okonomiyaki.toppingNegi)
                    in
                    Order.emptyOrder
                        |> Order.update (Order.AddBaseOrderItem { okonomiyaki = okonomiyaki, quantity = 1 })
                        |> Order.update (Order.AddStandaloneItem kaki)
                        |> Order.update (Order.AddStandaloneItem beer)
                        |> Order.calculateTotal
                        -- お好み焼き: 1000 + (100 + 100×2) + 250 + 300 = 1850
                        -- カキ焼き: 1500
                        -- ビール: 700
                        -- 合計: 4050
                        |> Expect.equal 4050
            , test "お好み焼き複数個 + 独立商品の注文" <|
                \_ ->
                    let
                        okonomiyaki =
                            Okonomiyaki.init Okonomiyaki.YasaiIri
                                |> Okonomiyaki.update (Okonomiyaki.SelectNoodleKind Okonomiyaki.Soba)
                    in
                    Order.emptyOrder
                        |> Order.update (Order.AddBaseOrderItem { okonomiyaki = okonomiyaki, quantity = 1 })
                        |> Order.update (Order.IncrementQuantity 0)
                        |> Order.update (Order.AddStandaloneItem beer)
                        |> Order.calculateTotal
                        -- お好み焼き2つ: (1000 + (100 + 100×2)) × 2 = 2600
                        -- ビール: 700
                        -- 合計: 3300
                        |> Expect.equal 3300
            ]
        , describe "注文操作"
            [ test "お好み焼きを追加する" <|
                \_ ->
                    Order.emptyOrder
                        |> Order.update (Order.AddBaseOrderItem { okonomiyaki = Okonomiyaki.init Okonomiyaki.YasaiIri, quantity = 1 })
                        |> .items
                        |> List.length
                        |> Expect.equal 1
            , test "独立商品を追加する" <|
                \_ ->
                    Order.emptyOrder
                        |> Order.update (Order.AddStandaloneItem kaki)
                        |> .items
                        |> List.length
                        |> Expect.equal 1
            , test "同じ独立商品を複数回追加すると数量が増える" <|
                \_ ->
                    Order.emptyOrder
                        |> Order.update (Order.AddStandaloneItem beer)
                        |> Order.update (Order.AddStandaloneItem beer)
                        |> .items
                        |> List.head
                        |> Maybe.map .content
                        |> Expect.equal (Just (StandaloneOrder { menuItem = beer, quantity = 2 }))
            , test "お好み焼きの数量を増やす" <|
                \_ ->
                    Order.emptyOrder
                        |> Order.update (Order.AddBaseOrderItem { okonomiyaki = Okonomiyaki.init Okonomiyaki.YasaiIri, quantity = 1 })
                        |> Order.update (Order.IncrementQuantity 0)
                        |> .items
                        |> List.head
                        |> Maybe.map .content
                        |> Expect.equal (Just (BaseOrder { okonomiyaki = Okonomiyaki.init Okonomiyaki.YasaiIri, quantity = 2 }))
            , test "お好み焼きの数量を減らす" <|
                \_ ->
                    Order.emptyOrder
                        |> Order.update (Order.AddBaseOrderItem { okonomiyaki = Okonomiyaki.init Okonomiyaki.YasaiIri, quantity = 1 })
                        |> Order.update (Order.IncrementQuantity 0)
                        |> Order.update (Order.DecrementQuantity 0)
                        |> .items
                        |> List.head
                        |> Maybe.map .content
                        |> Expect.equal (Just (BaseOrder { okonomiyaki = Okonomiyaki.init Okonomiyaki.YasaiIri, quantity = 1 }))
            , test "お好み焼きの数量を1から減らすと削除される" <|
                \_ ->
                    Order.emptyOrder
                        |> Order.update (Order.AddBaseOrderItem { okonomiyaki = Okonomiyaki.init Okonomiyaki.YasaiIri, quantity = 1 })
                        |> Order.update (Order.DecrementQuantity 0)
                        |> .items
                        |> List.length
                        |> Expect.equal 0
            ]
        , describe "そば入り・うどん入りの価格計算"
            [ test "そば入り単体は1300円" <|
                \_ ->
                    Order.emptyOrder
                        |> Order.update (Order.AddBaseOrderItem { okonomiyaki = Okonomiyaki.init Okonomiyaki.SobaIri, quantity = 1 })
                        |> Order.calculateTotal
                        -- 1000 + (100 + 100×2)（そば1玉）= 1300
                        |> Expect.equal 1300
            , test "うどん入り単体は1300円" <|
                \_ ->
                    Order.emptyOrder
                        |> Order.update (Order.AddBaseOrderItem { okonomiyaki = Okonomiyaki.init Okonomiyaki.UdonIri, quantity = 1 })
                        |> Order.calculateTotal
                        -- 1000 + (100 + 100×2)（うどん1玉）= 1300
                        |> Expect.equal 1300
            ]
        ]


-- テスト用のメニュー項目（本番のメニュー一覧は public/menu.json 側で管理する）


kaki : Menu.MenuItem
kaki =
    { id = "grilled-kaki", name = "カキ焼き", category = Grilled, price = FixedPrice 1500 }


beer : Menu.MenuItem
beer =
    { id = "drink-beer", name = "ビール（瓶）", category = Drink, price = FixedPrice 700 }
