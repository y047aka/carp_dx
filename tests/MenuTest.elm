module MenuTest exposing (suite)

import Expect
import Menu exposing (MenuItem)
import MenuData exposing (..)
import Okonomiyaki
import Test exposing (..)


suite : Test
suite =
    describe "Menu"
        [ describe "お好み焼き（ベース）"
            [ testMenuItem "野菜入り" 1000 baseYasai
            , testMenuItem "そば入り" 1300 baseSoba
            , testMenuItem "うどん入り" 1300 baseUdon
            ]
        , describe "トッピング"
            [ testTopping "イカ天" 250 Okonomiyaki.toppingIkaten
            , testTopping "もち" 250 Okonomiyaki.toppingMochi
            , testTopping "ねぎかけ" 300 Okonomiyaki.toppingNegi
            , testTopping "ニンニク" 300 Okonomiyaki.toppingGarlic
            , testTopping "チーズ" 350 Okonomiyaki.toppingCheese
            , testTopping "イカ" 500 Okonomiyaki.toppingSquid
            , testTopping "エビ" 500 Okonomiyaki.toppingShrimp
            ]
        , describe "焼き物"
            [ testMenuItem "カキ焼き" 1500 grilledKaki
            , testMenuItem "ホタテ焼き" 1300 grilledHotate
            , testMenuItem "イカ焼き" 1100 grilledIka
            , testMenuItem "ネギ焼き" 1100 grilledNegiYaki
            , testMenuItem "とん平" 1100 grilledTonpei
            ]
        , describe "飲み物"
            [ testMenuItem "ビール（瓶）" 700 drinkBeer
            , testMenuItem "ノンアルコールビール" 650 drinkNonAlcoholicBeer
            , testMenuItem "島レモン" 750 drinkLemonBottole
            , testMenuItem "レモンサワー" 650 drinkLemonCan
            , testMenuItem "角ハイボール" 750 drinkHighBall
            , testMenuItem "ウーロンハイ" 650 drinkOolongHigh
            , testMenuItem "日本酒" 700 drinkSake
            , testMenuItem "ウーロン茶" 400 drinkOolongTea
            , testMenuItem "コーラ" 400 drinkCoke
            ]
        , describe "メニュー項目の整合性"
            [ test "すべてのメニュー項目にIDが設定されている" <|
                \_ ->
                    allMenuItems
                        |> List.all (\item -> not (String.isEmpty item.id))
                        |> Expect.equal True
            , test "すべてのメニュー項目に名前が設定されている" <|
                \_ ->
                    allMenuItems
                        |> List.all (\item -> not (String.isEmpty item.name))
                        |> Expect.equal True
            , test "すべてのメニュー項目の価格が正の数" <|
                \_ ->
                    allMenuItems
                        |> List.all (\item -> item.price > 0)
                        |> Expect.equal True
            , test "全18品目が登録されている（ベース4種・焼き物5種・飲み物9種）" <|
                \_ ->
                    allMenuItems
                        |> List.length
                        |> Expect.equal 18
            ]
        ]


testMenuItem : String -> Int -> MenuItem -> Test
testMenuItem expectedName expectedPrice item =
    describe expectedName
        [ test "名前が正しい" <|
            \_ -> Expect.equal expectedName item.name
        , test "価格が正しい" <|
            \_ -> Expect.equal expectedPrice item.price
        ]


testTopping : String -> Int -> Okonomiyaki.Topping -> Test
testTopping expectedName expectedPrice topping =
    describe expectedName
        [ test "名前が正しい" <|
            \_ -> Expect.equal expectedName topping.name
        , test "価格が正しい" <|
            \_ -> Expect.equal expectedPrice topping.price
        ]
