---
categories: [Lean]
date: 2026-12-19T21:17:07+09:00
title: "Leanで証明されたアプリケーションを作りたい"
---
κeenです。最近はvibe codingで定理証明をするのが流行ってるらしいですね。どうやらLLMのおかげで定理証明のコストを踏み倒せるとか、なんなら示したい定理自体もLLMが書いてくれるから人間はやりたいことを書くだけでいいとか。本当だったら夢がありますね。一つ、試してみましょう。

<!--more-->

目指すのはEnd to Endと言うか、完成したプログラムに入力を与えると求めた出力が得られることを証明したアプリケーションです。軽くWebアプリケーションでも作ってみましょうか。今流行りのLeanを使っていきます。お前はIdrisを使えよって怒られそうですが、たまには流行りに乗ってもいいじゃないですか。

今Leanでアプリケーションを証明するならお気に入りの言語でアプリケーションを書いたあとにそれを何かしらの手段でLeanに翻訳して証明する方法と、そもそもアプリケーション自体をLeanで書いてしまう方法があります。
Webアプリケーションを書くならWebアプリケーションフレームワークを使うことになりますが、それまで含めてLeanに翻訳して証明するのはちょっときつそうなのでLeanでアプリケーションを作ることにします。まあ、そうするとLeanでWebアプリケーションフレームワークを作る必要があるのですが、LLMは既存のコードをいじるより新しくコードを書く方が得意なようなのでクリアできる気がします。イチから作ってみましょう。

全体的に、「証明されたWebアプリケーションがほしいからまずはフレームワーク作って」「作ったやつに証明つけた？」のようにおおざっぱに作りたいものだけ伝えて自分は中身を見ずに進める方針です。

## フレームワーク

ひとまずコードを置いておきます

[KeenS/lean4-waf-experiment](https://github.com/KeenS/lean4-waf-experiment)

なんとなく証明つきアプリケーションとなるとproof carrying codeでめちゃくちゃ複雑な型をしてそうに思えますが、意外とシンプルな形になります。`step` 関数をみてみましょう。型 `S` の状態を持っていて、リクエストを受けるとレスポンスと新しい状態を返します。

```lean
structure App (S : Type) where
  init : S
  step : Request → S → S × Response

```

この定義下で、1ステップ(1リクエストの処理)で欲しい定理が証明できれば以下の補題から任意個のリクエストがきても正しいことが言える訳です。

```lean
def run {S} (app : App S) (s : S) : List Request → S × List Response
  /- 実装略 -/

theorem run_ind (app) (P : S → Prop)
    (hstep : ∀ req s, P s → P (app.step req s).1)
    (s) (hs : P s) (reqs) :
    P (run app s reqs).1
  /- 証明略 -/

```

## 簡単なアプリケーション
TODOアプリを書いてみましょう。先に掲載したフレームワークの `Todo/` ディレクトリ下にアプリケーションがあります。

アプリケーションの状態は `Catalog` という名前で保持しています。


```lean
/-- The todo catalog. It starts as an empty `todos` relvar. Each step is one match. -/
def todo : App Catalog where
  init := todoInit
  step := serve
```


例えば `GET /api/todos` や `POST /api/todos` を処理する関数はこう書かれています。

```lean
/-- `GET` or `HEAD /api/todos`. The catalog stays. -/
def jsonListGet (_ : Unit) (_req : Request) (cat : Catalog) : Catalog × Response :=
  (cat, jsonResponse Status.ok [] (rowsJson (storedTodos cat) (readTags cat)))

/-- `POST /api/todos`. The body is `{"title": ...}`. Anything else does not reach the command. -/
def jsonListPost (_ : Unit) (req : Request) (cat : Catalog) : Catalog × Response :=
  let step := postTitle cat (req.readJson >>= titleOf)
  (step.1, jsonVerdict step.2 (rowsJson (storedTodos step.1) (readTags step.1)))
```

GETリクエストはDBからデータを読み出すだけなので `cat` を更新してないのも見てとれます。

さらにその内側の関数はこうなっています。

```lean
/-- What a decoded command did. `accept` stored it, `invalid` was not a value,
`absent` named something that is not stored, `taken` is a name already stored,
and `unsigned` has no single signed-in name. -/
inductive Verdict where
  | accept
  | invalid
  | absent
  | taken
  | unsigned
  deriving BEq

/-- Store a decoded title. `none` is not a title, so the catalog stays. -/
def postTitle (cat : Catalog) (title : Option String) : Catalog × Verdict :=
  match title with
  | none => (cat, .invalid)
  | some title => (postTodos cat title, .accept)

/-- Store `todos UNION` one open row at a fresh id. -/
def postTodos (cat : Catalog) (title : String) : Catalog :=
  storeTodos cat (addQuery todosRel title)
```

DBからの情報の出し入れに加えてほんのちょっとだけロジックを感じます。

### DB?
そういえばDBからデータを読み出すのはどうしてるのでしょう。
SQLの発効自体はできますが、今回の我々は証明されたアプリケーションを書くことでした。
外部のシステムの返す結果が望んでいるものであることはどう証明しましょう。
SQLを使っているならば書いたSQLが自分の欲しい集合を返していることを証明しないといけません。


今回はどうしてるかというと、DBをLeanで作りました。自分で作って内部のシステムにしてしまえば外部のシステムとのやりとりのことを考えなくてよくなります。
まあ、これは既存の手法を調べるのが面倒だったからで、現実的にはSQLをdeep embdedしたフレームワーク、要は証明つきクエリビルダをもってきてクエリを構築しつつ結果の集合に証明をつけることになると思います。


TODOを追加するクエリとかそれを発効する関数とかを用意しています。

```lean
/-- Create one open row. The id is one past every id `q` still denotes. -/
def addQuery (q : Query (Nat × Task)) (title : String) : Query (Nat × Task) :=
  Crud.create q { title := title, done := false }

/-- Write `q` over `todos`. The expression is read from this catalog. -/
def storeTodos (cat : Catalog) (q : Query (Nat × Task)) : Catalog :=
  Catalog.assign cat rowCodec todosName q
```


今回の話はDBでしたが、より一般にCで書かれたライブラリや外部のシステムと連携するときはどうにかしてインタフェースを決めて証明するなり信じるなりしないといけなくなります。SQLはまだ仕様が決まってるのでマシな方ですが、現実のアプリケーションだとそういう相手ばかりではないでしょう。
特に仕様にある振舞の範囲を越えて、例えば通信が途切れたとか、連携しているAPIの仕様が変わったとか、ライブラリにバグがあったとか、そういったケースの扱いはどうすればいいんでしょうね。

因みにC言語に関してはCをdeep embdedして証明に含めてしまうという離れ業もあるらしいです。詳しい人が解説してくれるといいですね。

### 証明しよう
今回の目的はアプリケーションの証明を書くことなのでした。証明していきましょう。

アプリケーション全体の振舞の証明はやや退屈です。  「`PUT /api/todos` したあとにDBにTODOができていること」のような仕様は分解して、「`PUT /api/todos` すると `postTodos` 関数が呼ばれること」と「`postTodos` したあとにDBにTODOができていること」のような証明を組み合わせます。ルーティングの証明はただの条件分岐の塊なので関数に関する証明を載せるとこうです。

``` lean
theorem api_post_adds (title : String) (cat : Catalog) (rows : List (Nat × Task))
    (h : readTodos cat = some rows) (hi : indexed rows) :
    readTodos (todo.step (onJson .post apiListPath () (titleJson title)) cat).1 =
      some (rows ++ [(rows.length, { title := title, done := false })]) := by
  have hdec : (onJson .post apiListPath () (titleJson title)).readJson >>= titleOf =
      some title := by
    rw [onJson_read]
    simpa using titleOf_title title
  rw [step_run (onJson .post apiListPath () (titleJson title)) cat,
    serve_post_api_on (titleJson title) cat,
    jsonListPost_some (onJson .post apiListPath () (titleJson title)) cat title hdec,
    read_postTodos cat rows title h]
  unfold postedRows
  rw [add_rows rows hi title]
```

もう少し内側のロジックの証明になると実際にDBに保存する関数を呼び出して状態を検査したりしてそれっぽくなります。

``` lean
theorem postTodos_eq (cat : Catalog) (rows : List (Nat × Task)) (title : String)
    (h : readTodos cat = some rows) :
    postTodos cat title = saved cat rows (postedRows rows title) := by
  unfold postTodos storeTodos Catalog.assign Catalog.assignFrom saved
  have hr : Catalog.readList cat rowCodec todosName = rows :=
    Catalog.readList_of_read cat rowCodec todosName (by simpa [readTodos] using h)
  rw [hr, post_eval cat rows title h]

theorem read_postTodos (cat : Catalog) (rows : List (Nat × Task)) (title : String)
    (h : readTodos cat = some rows) :
    readTodos (postTodos cat title) = some (postedRows rows title) := by
  rw [postTodos_eq cat rows title h]
  exact read_saved cat rows (postedRows rows title) h
    (postedRows_nodup rows title)
```

因みにDBに保存している箇所の証明はここ。1行保存するくらいならよくある処理なのである程度はフレームワークが面倒みてくれます。

``` lean
theorem post_eval (cat : Catalog) (rows : List (Nat × Task)) (title : String)
    (h : readTodos cat = some rows) :
    cat.eval (addQuery todosRel title) = postedRows rows title :=
  Crud.create_bridge cat todosRel rows { title := title, done := false }
    (eval_todos cat rows h) (read_nodup cat rows h)
```


### こいつ、やりやがったな

1つ開発中に印象的だったエピソードを共有しましょう。

「`POST`した直後に`GET`すると`POST`した内容が含まれる」だとちょっと証明として弱いと思いませんか？これならテストで書いても大して変わらなそうです。折角証明するなら「`POST`したあと、任意の`GET`や関係ないIDの`DELETE`をいくら挟んでも`GET`したら`POST`した内容が含まれる」の方がよくないですか？LLMに依頼して証明してもらいましょう。

すると、できませんという回答が返ってきました。

なぜ？と問い詰めると `DELETE` するとIDが変わるからと言います。

さらになぜ？と問いつめると、予想外の回答が返ってきます。


実はDBにデータを書き込んでおらず、メモリ内のリストにデータを保存していました。そしてIDは先頭からの番号だったので中間のデータを削除するとIDがずれてしまって定理が成り立たなかったのです。こいつ、やりやがったな。

普段のプログラミングのノリだとチュートリアルでもある程度は妥当な実装を採用しますが、、定理証明支援系だと証明が楽になるようにサボった実装が採用されることがままあります。正しさにしか興味がないんでね。LLMもそのノリでコーディングしているようで、こういう罠が結構あります。

### 正しいアプリケーション？

今みたいなエピソードは置いておいて、これで絶対にバグのないアプリケーションはできたでしょうか。

正直まだ足りません。アプリケーションは更新し続けるものなので、前のアプリケーションが書いたDBの状態から新しいアプリを立ち上げてもよいかとかの運用にまつわる定理がないからです。
DBのマイグレーションをしてもバグがないこととか、マイグレーション中にデータの齟齬が起きないこととか、Blue-Green Deploy中にも正しく振る舞うこととか、証明しないといけない性質はまだまだたくさんあります。かなり大変そうですね。



## 感想とか

全部AI任せはやっぱきついです。上に書いたエピソードの件もありますが、全体的にどういう体系でどういった定理が証明されているかを把握してないと現在地が分からなくなります。ちゃんと自分のほしいものになってるかは自分の目で確認しないといけませんからね。
一見LLMは難しいことを全部やってくれそうですが、自分が作りたいものの本質的な難しさはやっぱり自分で向き合うしかないようです。

また、Leanはやっぱりこういうのには向いてないんじゃないかな。最近Leanが注目されてるのは大学学部生程度の数学を実装したMathlibがあるから数学者に都合がよかっただけで、アプリケーションの正しさの検証にはRocqとかの老舗の方が向いていそうです。一応Leanはプログラミング言語としてそのまま実行できるメリットがありますが、アプリケーションを書くプログラミング言語としてのLeanを評価してる人はみかけません。

さらに言うと、個人的にはそもそも定理証明支援系によるアプリケーションの検証は懐疑的です。特にアプリケーションを書くプログラミング言語と定理証明をするシステムを分けると管理するものが増えますし、証明したいものを抜き出すのにも経験のようなものが必要になります。プログラミング言語と地続きで正しさを検証できてほしいです。つまり、プログラミング言語と定理証明支援系が別々にあったり、実行もできる定理証明支援系があるのではなく、プログラミング言語に定理証明支援機能も載っていてほしいです。まあ、後ろ2つは本質的には違わないですが、ライブラリやランタイムの作り込みとか言語デザインとかの部分で案外影響があります。ということで依存型のあるプログラミング言語Idrisはみなさんどうですか？


………というブログを書こうと思って2週間くらい放置してたらAnthropicが依存型のあるRustみたいな言語を出してきちゃった……

[anthropics/rattle](https://github.com/anthropics/rattle)

少なくともκeenの要求する機能は満たしていそうです。これが今後どうなるかは分かりませんが、流行ると夢がありますね。
