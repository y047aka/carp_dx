module MenuTest exposing (suite)

import Expect
import Json.Decode as Decode
import Menu exposing (MenuCategory(..), MenuItem, Price(..))
import Okonomiyaki exposing (BaseKind(..))
import Test exposing (..)


suite : Test
suite =
    describe "Menu（外部 JSON メニューカタログ）"
        [ describe "decodeCatalog：正常系"
            [ test "3カテゴリ・並び順つきでデコードできる" <|
                \_ ->
                    decodeCatalog validMenu
                        |> Result.map (List.map .name)
                        |> Expect.equal (Ok [ "お好み焼き", "焼き物", "飲み物" ])
            , test "カテゴリごとの品目数が正しい" <|
                \_ ->
                    decodeCatalog validMenu
                        |> Result.map (List.map (\category -> List.length category.items))
                        |> Expect.equal (Ok [ 2, 1, 1 ])
            , test "固定価格の品目は price をそのまま読む" <|
                \_ ->
                    decodeCatalog validMenu
                        |> Result.andThen (itemsOf "焼き物" >> List.head >> Result.fromMaybe "品目が見つからない")
                        |> Expect.equal (Ok { id = "grilled-kaki", name = "カキ焼き", category = Grilled, price = FixedPrice 1500 })
            , test "baseKind の品目は BaseKind として復元される" <|
                \_ ->
                    decodeCatalog validMenu
                        |> Result.andThen (itemsOf "お好み焼き" >> List.head >> Result.fromMaybe "品目が見つからない")
                        |> Expect.equal (Ok { id = "base-soba", name = "そば入り", category = Base, price = OkonomiyakiPrice SobaIri })
            , test "JSON の価格を書き換えると Elm の再コンパイルなしで価格が変わる" <|
                \_ ->
                    let
                        menu price =
                            "{ \"categories\": [ { \"id\": \"drink\", \"name\": \"飲み物\", \"items\": ["
                                ++ "{ \"id\": \"drink-beer\", \"name\": \"ビール（瓶）\", \"price\": "
                                ++ String.fromInt price
                                ++ " } ] } ] }"
                    in
                    ( decodeCatalog (menu 700) |> Result.andThen firstItemPrice
                    , decodeCatalog (menu 750) |> Result.andThen firstItemPrice
                    )
                        |> Expect.equal (Ok 700, Ok 750)
            ]
        , describe "decodeCatalog：異常系"
            [ test "不明なカテゴリ id はエラー" <|
                \_ ->
                    expectFailure "不明なカテゴリの id です: dessert" """{ "categories": [ { "id": "dessert", "name": "デザート", "items": [ { "id": "a", "name": "a", "price": 100 } ] } ] }"""
            , test "不明な baseKind はエラー" <|
                \_ ->
                    expectFailure "不明な baseKind です: yaki-soba" """{ "categories": [ { "id": "base", "name": "お好み焼き", "items": [ { "id": "a", "name": "a", "baseKind": "yaki-soba" } ] } ] }"""
            , test "price も baseKind もない品目はエラー" <|
                \_ ->
                    expectFailure "baseKind" """{ "categories": [ { "id": "grilled", "name": "焼き物", "items": [ { "id": "a", "name": "a" } ] } ] }"""
            , test "baseKind と price の両方の指定はエラー" <|
                \_ ->
                    expectFailure "両方は指定できません" """{ "categories": [ { "id": "base", "name": "お好み焼き", "items": [ { "id": "a", "name": "a", "baseKind": "soba", "price": 1300 } ] } ] }"""
            , test "categories フィールド欠落はエラー" <|
                \_ ->
                    decodeCatalog "{ \"items\": [] }"
                        |> Expect.err
            ]
        , describe "検証"
            [ test "品目 ID の重複はエラー" <|
                \_ ->
                    expectFailure "品目 ID が重複しています: a" """{ "categories": [ { "id": "grilled", "name": "焼き物", "items": [ { "id": "a", "name": "イカ焼き", "price": 1100 }, { "id": "a", "name": "とん平", "price": 1100 } ] } ] }"""
            , test "品目のないカテゴリはエラー" <|
                \_ ->
                    expectFailure "カテゴリ「焼き物」に品目がありません" """{ "categories": [ { "id": "grilled", "name": "焼き物", "items": [] } ] }"""
            , test "カテゴリが1つもないのはエラー" <|
                \_ ->
                    expectFailure "カテゴリが1つもありません" "{ \"categories\": [] }"
            , test "価格が0円以下の品目はエラー" <|
                \_ ->
                    expectFailure "品目「コーラ」の価格が0円以下です" """{ "categories": [ { "id": "drink", "name": "飲み物", "items": [ { "id": "a", "name": "コーラ", "price": 0 } ] } ] }"""
            , test "品名が空の品目はエラー" <|
                \_ ->
                    expectFailure "品名が空の品目があります（id: a）" """{ "categories": [ { "id": "drink", "name": "飲み物", "items": [ { "id": "a", "name": "  ", "price": 400 } ] } ] }"""
            ]
        , describe "priceOf：お好み焼きの料金は Elm のドメインロジックで決まる"
            [ test "野菜入り（麺なし）は1000円" <|
                \_ ->
                    baseItem "base-yasai" "野菜入り" YasaiIri
                        |> Menu.priceOf
                        |> Expect.equal 1000
            , test "そば入りはそば1玉ぶんを含み1300円" <|
                \_ ->
                    baseItem "base-soba" "そば入り" SobaIri
                        |> Menu.priceOf
                        |> Expect.equal 1300
            , test "うどん入りはうどん1玉ぶんを含み1300円" <|
                \_ ->
                    baseItem "base-udon" "うどん入り" UdonIri
                        |> Menu.priceOf
                        |> Expect.equal 1300
            , test "全部入りは2000円" <|
                \_ ->
                    baseItem "base-zenbu-iri" "全部入り" ZenbuIri
                        |> Menu.priceOf
                        |> Expect.equal 2000
            , test "固定価格の品目は JSON の価格をそのまま返す" <|
                \_ ->
                    fixedItem "grilled-kaki" "カキ焼き" Grilled 1500
                        |> Menu.priceOf
                        |> Expect.equal 1500
            ]
        , describe "baseKindOf / baseNameOf"
            [ test "ベース品目は BaseKind を返す" <|
                \_ ->
                    baseItem "base-soba" "そば入り" SobaIri
                        |> Menu.baseKindOf
                        |> Expect.equal (Just SobaIri)
            , test "固定価格の品目は Nothing を返す" <|
                \_ ->
                    fixedItem "grilled-kaki" "カキ焼き" Grilled 1500
                        |> Menu.baseKindOf
                        |> Expect.equal Nothing
            , test "baseNameOf はカタログの品名を返す（JSON が品名の単一情報源）" <|
                \_ ->
                    decodeCatalog validMenu
                        |> Result.map (\catalog -> Menu.baseNameOf catalog SobaIri)
                        |> Expect.equal (Ok "そば入り")
            , test "baseNameOf はカタログに無いと Okonomiyaki の標準名にフォールバックする" <|
                \_ ->
                    decodeCatalog validMenu
                        |> Result.map (\catalog -> Menu.baseNameOf catalog ZenbuIri)
                        |> Expect.equal (Ok "全部入り")
            ]
        , describe "itemsIn"
            [ test "カテゴリの品目だけを返す" <|
                \_ ->
                    decodeCatalog validMenu
                        |> Result.map (Menu.itemsIn Drink >> List.map .name)
                        |> Expect.equal (Ok [ "ビール（瓶）" ])
            , test "存在しないカテゴリは空リスト" <|
                \_ ->
                    decodeCatalog validMenu
                        |> Result.map (Menu.itemsIn Topping >> List.length)
                        |> Expect.equal (Ok 0)
            ]
        ]


-- テスト用データ


{-| テスト用のメニュー JSON。 -}
validMenu : String
validMenu =
    """
    { "categories": [
        { "id": "base", "name": "お好み焼き", "items": [
            { "id": "base-soba", "name": "そば入り", "baseKind": "soba" },
            { "id": "base-yasai", "name": "野菜入り", "baseKind": "yasai" }
        ] },
        { "id": "grilled", "name": "焼き物", "items": [
            { "id": "grilled-kaki", "name": "カキ焼き", "price": 1500 }
        ] },
        { "id": "drink", "name": "飲み物", "items": [
            { "id": "drink-beer", "name": "ビール（瓶）", "price": 700 }
        ] }
    ] }
    """


decodeCatalog : String -> Result String Menu.Catalog
decodeCatalog source =
    Decode.decodeString Menu.decodeCatalog source
        |> Result.mapError Decode.errorToString


{-| デコードが失敗し、そのエラーメッセージに `fragment` が含まれることを確認する。 -}
expectFailure : String -> String -> Expect.Expectation
expectFailure fragment source =
    case decodeCatalog source of
        Err message ->
            if String.contains fragment message then
                Expect.pass

            else
                Expect.fail ("エラーメッセージに「" ++ fragment ++ "」を含むものと予想しましたが、次が返りました:\n" ++ message)

        Ok _ ->
            Expect.fail "エラーになるものと予想しましたが、デコードに成功しました"


itemsOf : String -> Menu.Catalog -> List MenuItem
itemsOf name catalog =
    catalog
        |> List.filter (\category -> category.name == name)
        |> List.concatMap .items


firstItemPrice : Menu.Catalog -> Result String Int
firstItemPrice catalog =
    catalog
        |> List.concatMap .items
        |> List.head
        |> Result.fromMaybe "品目が見つからない"
        |> Result.map Menu.priceOf


baseItem : String -> String -> BaseKind -> MenuItem
baseItem id name kind =
    { id = id, name = name, category = Base, price = OkonomiyakiPrice kind }


fixedItem : String -> String -> MenuCategory -> Int -> MenuItem
fixedItem id name category price =
    { id = id, name = name, category = category, price = FixedPrice price }
