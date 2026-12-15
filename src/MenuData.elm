module MenuData exposing
    ( allMenuItems
    , baseYasai
    , baseSoba
    , baseUdon
    , baseZenbuIri
    , menuItemToBaseKind
    , grilledKaki
    , grilledHotate
    , grilledIka
    , grilledNegiYaki
    , grilledTonpei
    , drinkBeer
    , drinkNonAlcoholicBeer
    , drinkLemonBottole
    , drinkLemonCan
    , drinkHighBall
    , drinkOolongHigh
    , drinkSake
    , drinkOolongTea
    , drinkCoke
    )

import Menu exposing (MenuCategory(..), MenuItem)
import Okonomiyaki exposing (BaseKind(..))



-- お好み焼きベース


{-| 野菜入りお好み焼き（デフォルト麺なし、1000円）。 -}
baseYasai : MenuItem
baseYasai =
    { id = "base-yasai"
    , name = "野菜入り"
    , price = 1000
    , category = Base
    }


{-| そば入りお好み焼き（1300円）。

`price` にそば1玉分の料金が含まれている。

-}
baseSoba : MenuItem
baseSoba =
    { id = "base-soba"
    , name = "そば入り"
    , price = 1300
    , category = Base
    }


{-| うどん入りお好み焼き（1300円）。

`price` にうどん1玉分の料金が含まれている。

-}
baseUdon : MenuItem
baseUdon =
    { id = "base-udon"
    , name = "うどん入り"
    , price = 1300
    , category = Base
    }


{-| 全部入りお好み焼き（ベース600円）。

麺の種類を選ばず、イカ・エビのトッピング込みで麺1玉時に2000円になる。
価格計算: basePrice(1000 - 割引300 = 700) + noodlePrice(100 + 100×qty) + toppingsPrice(1000)
例: そばまたはうどん1玉(qty=2): 700 + (100 + 100×2) + 1000 = 2000円

-}
baseZenbuIri : MenuItem
baseZenbuIri =
    { id = "base-zenbu-iri"
    , name = "全部入り"
    , price = 600
    , category = Base
    }


{-| `MenuItem` から `BaseKind` へ変換する。

ベース用 `MenuItem` の `id` で検索し、対応する `BaseKind` を返す。
ベース以外の `MenuItem` は `Nothing` を返す。

-}
menuItemToBaseKind : MenuItem -> Maybe Okonomiyaki.BaseKind
menuItemToBaseKind menuItem =
    baseMenuEntries
        |> List.filter (\e -> e.menuItem.id == menuItem.id)
        |> List.head
        |> Maybe.map .baseKind


baseMenuEntries : List { menuItem : MenuItem, baseKind : BaseKind }
baseMenuEntries =
    [ { menuItem = baseYasai, baseKind = YasaiIri }
    , { menuItem = baseSoba, baseKind = SobaIri }
    , { menuItem = baseUdon, baseKind = UdonIri }
    , { menuItem = baseZenbuIri, baseKind = ZenbuIri }
    ]



-- 焼き物


grilledKaki : MenuItem
grilledKaki =
    { id = "grilled-kaki"
    , name = "カキ焼き"
    , price = 1500
    , category = Grilled
    }


grilledHotate : MenuItem
grilledHotate =
    { id = "grilled-hotate"
    , name = "ホタテ焼き"
    , price = 1300
    , category = Grilled
    }


grilledIka : MenuItem
grilledIka =
    { id = "grilled-ika"
    , name = "イカ焼き"
    , price = 1100
    , category = Grilled
    }


grilledNegiYaki : MenuItem
grilledNegiYaki =
    { id = "grilled-negi-yaki"
    , name = "ネギ焼き"
    , price = 1100
    , category = Grilled
    }


grilledTonpei : MenuItem
grilledTonpei =
    { id = "grilled-tonpei"
    , name = "とん平"
    , price = 1100
    , category = Grilled
    }



-- 飲み物


drinkBeer : MenuItem
drinkBeer =
    { id = "drink-beer"
    , name = "ビール（瓶）"
    , price = 700
    , category = Drink
    }


drinkNonAlcoholicBeer : MenuItem
drinkNonAlcoholicBeer =
    { id = "drink-non-alcoholic-beer"
    , name = "ノンアルコールビール"
    , price = 650
    , category = Drink
    }


drinkLemonBottole : MenuItem
drinkLemonBottole =
    { id = "drink-lemon-bottle"
    , name = "島レモン"
    , price = 750
    , category = Drink
    }


drinkLemonCan : MenuItem
drinkLemonCan =
    { id = "drink-lemon-can"
    , name = "レモンサワー"
    , price = 650
    , category = Drink
    }


drinkHighBall : MenuItem
drinkHighBall =
    { id = "drink-highball"
    , name = "角ハイボール"
    , price = 750
    , category = Drink
    }


drinkOolongHigh : MenuItem
drinkOolongHigh =
    { id = "drink-oolong-high"
    , name = "ウーロンハイ"
    , price = 650
    , category = Drink
    }


drinkSake : MenuItem
drinkSake =
    { id = "drink-sake"
    , name = "日本酒"
    , price = 700
    , category = Drink
    }


drinkOolongTea : MenuItem
drinkOolongTea =
    { id = "drink-oolong-tea"
    , name = "ウーロン茶"
    , price = 400
    , category = Drink
    }


drinkCoke : MenuItem
drinkCoke =
    { id = "drink-coke"
    , name = "コーラ"
    , price = 400
    , category = Drink
    }



-- 全メニュー項目のリスト


allMenuItems : List MenuItem
allMenuItems =
    -- お好み焼き
    (baseMenuEntries |> List.map .menuItem)
        ++ [ -- 焼き物
             grilledKaki
           , grilledHotate
           , grilledIka
           , grilledNegiYaki
           , grilledTonpei

           -- 飲み物
           , drinkBeer
           , drinkNonAlcoholicBeer
           , drinkLemonBottole
           , drinkLemonCan
           , drinkHighBall
           , drinkOolongHigh
           , drinkSake
           , drinkOolongTea
           , drinkCoke
           ]
