---
categories: [RDB]
date: 2026-12-18T20:38:37+09:00
title: "Option型があればRDBにNULL要らない説"
---
κeenです。リレーショナルデータベースでちょっと以前から気になってたことがあるので実験してみました。

<!--more-->

SQLのNULLの扱いって難しいですよね。テーブルを正規化するときは基本はNULLを使わないようにしますし、`col = NULL` って書いて思ったのと違う挙動した経験がある人もいるんじゃないでしょうか。
そもそも、RDBの元になったリレーション代数ではNULLは存在しないという話をきいたことがある人もいるかと思います。じゃあどうやって欠損値を表わすんだよというのはリレーション代数なりの回答はあるんですが、個人的にはあまりしっくりきてません。そこでリレーション代数にOption型を導入したものを考えてみました。

ちょっと導入が雑だったのでちゃんと説明しましょう。

まずリレーション代数というデータの集合とそれについての演算を扱ったものがあります。これを素直に実装したクエリ言語は例えばTutorial Dなんかが知られています。

一方、我々がよく使うSQLはこれをベースにしつつ、いくつか異なる点があります。

* NULLがある
* テーブは集合ではない
  + 重複を許している
  + 順序がある

これらの変更を加えたものを扱っているデータベースもリレーショナルデータベースと呼ばれてるのでややこしいんですが、今回はリレーショナルデータベースとは呼ばずにSQLと呼びます。

で、今回私がした実験はTutorial DをベースにしつつOption型を導入したものになります。つまり、欠損値を便利に扱うのにNULLの代わりにOption型を使えるんじゃないかという仮説です。リレーショナルデータベースと言われて真っ先に思いつくSQLとは直接は関係ないことに注意して下さい。

リポジトリはこれです:

[KeenS/rels](https://github.com/KeenS/rels)

雑にコードを読まずに生成させてるのでクォリティはイマイチですね


## 言語の基本
まず言語の紹介から。Tutorial Dをベースにしてるのであんまり独自な部分はないですけどね。

リレーションを作るのは以下のようにします。

```text
RELATION City { name TEXT, country TEXT } { KEY { name } };
```

SQLでいうところの `CREATE TABLE` 相当です。今更ですが、リレーショナルデータベースのいう「リレーション」はJOIN句のことではなくてテーブルのことを指すのは大丈夫ですよね？ここでは都市(の名前)とその国という関係を扱っています。関係は値の組(タプル)なのでNULLがありません。つまり、SQLでいうところのNULLABLEがないのです。

データの挿入は `INSERT` 文です。


```text
INSERT City RELATION {
  TUPLE { name "London", country "UK" },
  TUPLE { name "Paris", country "France" },
  TUPLE { name "Lyon", country "France" }
};
```

SQLでいう行はタプルになります。

クエリ、例えば射影はこう

```text
City { country };
```

結果はこう返ります。

```text
RELATION { country Text } { TUPLE { country "France" }, TUPLE { country "UK" } }
```

`WHERE` 句も使えます。

```text
City WHERE country = "France" AND name >= "L" AND name < "M";
```

こういう結果返ります。

```text
RELATION { name Text, country Text } { TUPLE { name "Lyon", country "France" } }
```

JOINもあります。が、SQLでいうところの `NATURAL JOIN` になります。

こういうリレーションがあったとして、

```text
TYPE Sno POSSREP { TEXT } CONSTRAINT value <> "";
TYPE Qty POSSREP { INT } CONSTRAINT value > 0;

RELATION S {
  sno Sno,
  sname TEXT,
  status INT,
  city TEXT
} { KEY { sno } };

RELATION SP {
  sno Sno,
  pno TEXT,
  qty Qty
} { KEY { sno, pno } };


INSERT S RELATION {
  TUPLE { sno Sno("S1"), sname "Smith", status 20, city "London" },
  TUPLE { sno Sno("S2"), sname "Jones", status 10, city "Paris" },
  TUPLE { sno Sno("S3"), sname "Blake", status 30, city "Paris" }
};


INSERT SP RELATION {
  TUPLE { sno Sno("S1"), pno "P1", qty Qty(300) },
  TUPLE { sno Sno("S1"), pno "P2", qty Qty(200) },
  TUPLE { sno Sno("S2"), pno "P1", qty Qty(100) }
};
```

こういうクエリを投げると
```text
((S WHERE status >= 20) JOIN SP) { sno, city, qty };
```

こういう結果が返ってきます。

```text
RELATION { sno Sno, city Text, qty Qty } { TUPLE { sno Sno("S1"), city "London", qty Qty(200) }, TUPLE { sno Sno("S1"), city "London", qty Qty(300) } }
```

リレーションの定義に `NULLABLE` がなく、クエリでのJOINも `NATURAL JOIN`しかないのでNULLが登場しないという訳です。


## Option型の部分

まあ、普通にRust風の文法で導入してます。リレーション代数はタプルの要素の型については何も言及してないのでOption型を導入しても特に問題は起きません。

```text
RELATION Pref { sno Sno, discount Option<INT> } { KEY { sno } };

INSERT Pref RELATION {
  TUPLE { sno Sno("S1"), discount Option<INT>::Some { value 10 } },
  TUPLE { sno Sno("S3"), discount Option<INT>::None }
};
```

クエリを投げるときに `None` の値が欲しいなら普通に `=` で比較できます。

```text
Pref WHERE discount = Option<INT>::None;
```

値があるかないかで分岐したいなら普通に `CASE` 式が使えます。パターンマッチできるのがポイントですね。

```text
(Pref WHERE sno = Sno("S1")) EXTEND {
  amount := CASE discount
    WHEN Option::Some { value v } THEN v
    WHEN Option::None THEN 0
  END
} { amount };
```

やってることはNULLがあるときと大差ないですが、型で明示されるので思わぬ挙動になることが少ないのはいいことですね。また、欠損値の扱いを構文にするのではなく式で記述できるようにしてるので拡張性というか、いちいち文法を生やさなくてもできることが広がります。

SQLでいうソートのNULLS LASTはどうするの？思い出して下さい。リレーションには順序がないのでした。つまりソートもないのでNULLS LASTとかに相当するものもありません。

## 拡張？

もっと一般に、代数的データ型とパターンマッチもありますが、ちょっと微妙だったかもしれません。

```text
Shape UNION {
  Circle { radius INT },
  Point
} CONSTRAINT CASE value
  WHEN Shape::Circle { radius r } THEN r > 0
  WHEN Shape::Point THEN TRUE
END;
```

データベースにおいてデータを作ったあとにデータ型が変わることはよくあります。それこそUNIONに列挙子を追加するなど。そういった場合に `CASE` 式どうするんだというのはまだ答えを出してないです。
全てのプログラムが管理下にあって全て静的に検査できるという強い仮定ができない状況だとどうすればいいんでしょうね。

型よりもデータの方が長生きというのはCommon LispのCLOSが近いかな？他にはOCaml周りで何かヒントになるのがあるのかも？詳しく調べられてないです。

# まとめ
`NULL` の代わりに `Option` を入れたリレーショナルDBはまあ普通に成立しそうですが、一般化して代数的データ型を入れるとちょっとつらそうでした。

他にも集合だけじゃなくて順序つき集合も扱えるようにするとか他の拡張も気になりますね。さすがにこれは探せば既存研究あるかな。

あ、因みにリレーション代数については私これで知りました。

[Amazon | Relational Theory for Computer Professionals: What Relational Databases Are Really All About | Date, Chris J | Languages & Tools](https://www.amazon.co.jp/dp/144936943X)

著者のデート氏はリレーション代数を提唱したコッド氏のIBM時代の同僚です。リレーション代数での欠損値の扱いとかも書いてます。
