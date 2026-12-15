module Menu exposing
    ( Catalog
    , Category
    , MenuCategory(..)
    , MenuItem
    , Price(..)
    , baseKindOf
    , baseNameOf
    , decodeCatalog
    , itemsIn
    , priceOf
    )

{-| メニューカタログ（外部 JSON）を読み込むモジュール。

メニューの一覧は `public/menu.json` にあり、アプリケーションは起動時にそれを
フラグとして受け取り、このモジュールのデコーダーで `Catalog` へ変換する。

## データとロジックの境界

  - **JSON 側（`public/menu.json`）**: 品目の一覧。カテゴリ・品名・固定価格・並び順。
  - **Elm 側（`Okonomiyaki`）**: 料金計算のルール。麺の料金、トッピング、割引。

お好み焼きのベース品目は JSON に `price` を書かない。料金は
`Price = OkonomiyakiPrice BaseKind` として表し、`priceOf` が `Okonomiyaki` の
計算ロジックから求める。そば入りの料金（そば1玉込みで1300円）のような
ドメインロジックは、引き続き Elm 側だけで管理する。

## JSON スキーマ

    { "categories":
        [ { "id": "base", "name": "お好み焼き", "items": [ ... ] } ]
    }

品目は、次のいずれかの形を書く。

  - お好み焼きのベース（料金は Elm が計算する）:
    `{ "id": "base-soba", "name": "そば入り", "baseKind": "soba" }`
    `baseKind` は `yasai` / `soba` / `udon` / `zenbu-iri`
  - 固定価格の品目（焼き物・飲み物など）:
    `{ "id": "grilled-kaki", "name": "カキ焼き", "price": 1500 }`

カテゴリの `id` は `base` / `topping` / `grilled` / `drink` のいずれか。
カテゴリの並び順がそのままタブの並び順になる。

## 検証

`decodeCatalog` はデコード後に検証を行い、データが壊れている場合は起動時に
エラーを表示する。検証内容: 品目 ID の重複、空のカテゴリ、空の品名、
固定価格が 0 円以下、`baseKind` と `price` の両方の指定。

-}

import Json.Decode as Decode exposing (Decoder)
import Okonomiyaki exposing (BaseKind(..))


-- 型定義


{-| メニューカタログ全体。先頭が最初のタブになる。 -}
type alias Catalog =
    List Category


{-| メニューのカテゴリ（タブ）。 -}
type alias Category =
    { category : MenuCategory
    , name : String
    , items : List MenuItem
    }


{-| メニューカテゴリ。振る舞い（お好み焼きの編集画面を開くかどうか）が決まっている
ため、JSON から追加できる開かれた集合にはしない。

-}
type MenuCategory
    = Base
    | Topping
    | Grilled
    | Drink


{-| メニューの1品目。 -}
type alias MenuItem =
    { id : String
    , name : String
    , category : MenuCategory
    , price : Price
    }


{-| 品目の料金。

  - `FixedPrice` は JSON に書かれた固定価格。
  - `OkonomiyakiPrice` はお好み焼きの構成から Elm が算出する料金。

-}
type Price
    = FixedPrice Int
    | OkonomiyakiPrice BaseKind


-- クエリ


{-| 特定カテゴリの品目一覧を返す。`Catalog` 自体が並び順付きのカテゴリ一覧である。 -}
itemsIn : MenuCategory -> Catalog -> List MenuItem
itemsIn category catalog =
    catalog
        |> List.filter (\entry -> entry.category == category)
        |> List.concatMap .items


{-| 品目の料金を返す。

お好み焼きのベース品目は `Okonomiyaki` の計算ロジックから料金を求めるため、
JSON に価格は書かなくてもよい。

-}
priceOf : MenuItem -> Int
priceOf item =
    case item.price of
        FixedPrice amount ->
            amount

        OkonomiyakiPrice kind ->
            Okonomiyaki.calculateTotal (Okonomiyaki.init kind)


{-| お好み焼きのベース品目を `BaseKind` に変換する。

ベース以外の品目は `Nothing` を返す。

-}
baseKindOf : MenuItem -> Maybe BaseKind
baseKindOf item =
    case item.price of
        OkonomiyakiPrice kind ->
            Just kind

        FixedPrice _ ->
            Nothing


{-| `BaseKind` に対応する品名をカタログから探す。

見つからない場合は `Okonomiyaki` 側の標準名にフォールバックする。

-}
baseNameOf : Catalog -> BaseKind -> String
baseNameOf catalog kind =
    catalog
        |> List.concatMap .items
        |> List.filter (\item -> baseKindOf item == Just kind)
        |> List.head
        |> Maybe.map .name
        |> Maybe.withDefault (Okonomiyaki.baseName (Okonomiyaki.init kind))



-- デコード


{-| 外部 JSON を `Catalog` に変換するデコーダー。

失敗時のメッセージは `Decode.errorToString` で表示可能な文字列にできる。
デコード後に検証を行い、データが壊れていれば `Decode.fail` で失敗させる。

-}
decodeCatalog : Decoder Catalog
decodeCatalog =
    catalogDecoder
        |> Decode.andThen
            (\catalog ->
                case validateCatalog catalog of
                    Ok validated ->
                        Decode.succeed validated

                    Err problem ->
                        Decode.fail problem
            )


catalogDecoder : Decoder Catalog
catalogDecoder =
    Decode.field "categories" (Decode.list categoryDecoder)


categoryDecoder : Decoder Category
categoryDecoder =
    Decode.field "id" Decode.string
        |> Decode.andThen
            (\id ->
                case categoryFromId id of
                    Just category ->
                        Decode.succeed category

                    Nothing ->
                        Decode.fail ("不明なカテゴリの id です: " ++ id ++ "（base / topping / grilled / drink のいずれか）")
            )
        |> Decode.andThen
            (\category ->
                Decode.map2 (Category category)
                    (Decode.field "name" Decode.string)
                    (Decode.field "items" (Decode.list (itemDecoder category)))
            )


categoryFromId : String -> Maybe MenuCategory
categoryFromId id =
    case id of
        "base" ->
            Just Base

        "topping" ->
            Just Topping

        "grilled" ->
            Just Grilled

        "drink" ->
            Just Drink

        _ ->
            Nothing


itemDecoder : MenuCategory -> Decoder MenuItem
itemDecoder category =
    Decode.map4 MenuItem
        (Decode.field "id" Decode.string)
        (Decode.field "name" Decode.string)
        (Decode.succeed category)
        priceDecoder


{-| 料金のデコード。

`baseKind` があればお好み焼きのベース、なければ `price` を固定価格として読む。
両方が書かれていればエラーにする（どちらが正なのかが不明になるため）。

-}
priceDecoder : Decoder Price
priceDecoder =
    Decode.value
        |> Decode.andThen priceFromValue


priceFromValue : Decode.Value -> Decoder Price
priceFromValue value =
    case Decode.decodeValue (Decode.field "baseKind" Decode.string) value of
        Ok rawKind ->
            if hasFixedPrice value then
                Decode.fail "baseKind と price の両方は指定できません"

            else
                case baseKindFromString rawKind of
                    Just kind ->
                        Decode.succeed (OkonomiyakiPrice kind)

                    Nothing ->
                        Decode.fail ("不明な baseKind です: " ++ rawKind ++ "（yasai / soba / udon / zenbu-iri のいずれか）")

        Err _ ->
            case Decode.decodeValue (Decode.field "price" Decode.int) value of
                Ok amount ->
                    Decode.succeed (FixedPrice amount)

                Err _ ->
                    Decode.fail "baseKind（お好み焼きのベース）または price（固定価格）のどちらかが必要です"


hasFixedPrice : Decode.Value -> Bool
hasFixedPrice value =
    Result.toMaybe (Decode.decodeValue (Decode.field "price" Decode.int) value) /= Nothing


baseKindFromString : String -> Maybe BaseKind
baseKindFromString raw =
    case raw of
        "yasai" ->
            Just YasaiIri

        "soba" ->
            Just SobaIri

        "udon" ->
            Just UdonIri

        "zenbu-iri" ->
            Just ZenbuIri

        _ ->
            Nothing



-- 検証


{-| デコードしたカタログを検証する。壊れたデータは起動時に明示的に失敗させる。 -}
validateCatalog : Catalog -> Result String Catalog
validateCatalog catalog =
    case catalogProblems catalog of
        [] ->
            Ok catalog

        problems ->
            Err (String.join "\n" problems)


catalogProblems : Catalog -> List String
catalogProblems catalog =
    let
        allItems =
            List.concatMap .items catalog

        problemsEmptyCatalog =
            if List.isEmpty catalog then
                [ "カテゴリが1つもありません" ]

            else
                []

        problemsEmptyCategory =
            catalog
                |> List.filter (\category -> List.isEmpty category.items)
                |> List.map (\category -> "カテゴリ「" ++ category.name ++ "」に品目がありません")

        problemsEmptyName =
            allItems
                |> List.filter (\item -> String.isEmpty (String.trim item.name))
                |> List.map (\item -> "品名が空の品目があります（id: " ++ item.id ++ "）")

        problemsInvalidPrice =
            allItems
                |> List.filter (\item -> isInvalidFixedPrice item.price)
                |> List.map (\item -> "品目「" ++ item.name ++ "」の価格が0円以下です")

        problemsDuplicateId =
            allItems
                |> List.map .id
                |> duplicated
                |> List.map (\id -> "品目 ID が重複しています: " ++ id)
    in
    List.concat
        [ problemsEmptyCatalog
        , problemsEmptyCategory
        , problemsEmptyName
        , problemsInvalidPrice
        , problemsDuplicateId
        ]


isInvalidFixedPrice : Price -> Bool
isInvalidFixedPrice price =
    case price of
        FixedPrice amount ->
            amount <= 0

        OkonomiyakiPrice _ ->
            False


duplicated : List String -> List String
duplicated ids =
    ids
        |> List.filter (\id -> List.length (List.filter (\other -> other == id) ids) > 1)
        |> List.foldr
            (\id acc ->
                if List.member id acc then
                    acc

                else
                    id :: acc
            )
            []

