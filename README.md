# AutoCAD AutoLISP ツール集

このフォルダは、AutoCADの作業効率化のための自作AutoLISP（オートリスポ）スクリプト管理・保存場所です。
各プログラムの具体的な使い方や仕様については、各マニュアルファイルを参照してください。

> [!TIP]
> **迷ったらこのコマンド！**  
> コマンドラインに **TOOL** と入力すると、全ツールの「案内・実行メニュー画面」が起動します。  
> コマンド名を覚えていなくても、画面から選んでクリックするだけでそのまま実行できます。

---

## 収録ツール一覧

| ツール名 | コマンド名 | 概要 | 詳細マニュアル | プログラム本体 |
| :--- | :--- | :--- | :--- | :--- |
| **TOOL_MENU** | TOOL | **全ツールの案内・一括実行ランチャーメニュー** | `README.md` | `TOOL_MENU.lsp` |
| **ROUTE** | ROUTE | **道路境界に沿って内輪差安全な車両軌跡を作図** | `ROUTE_MANUAL.md` | `ROUTE.lsp` |
| **TRACK** | TRACK | **JASO規格準拠 自動車旋回軌跡図・諸元表の自動作図** | `TRACK_MANUAL.md` | `TRACK.lsp` |
| **TURN** | TURN | **テキストの角度を選択線分の傾きに合わせる（逆さ防止）** | `TURN_MANUAL.md` | `TURN.lsp` |
| **STAIR_UI** | STAIRUI | ダイアログ画面で蹴上げ・踏面を入力して階段を作図 [m対応] | `STAIR_MANUAL.md` | `STAIR_UI.lsp` |
| **STAIR** | STAIR | 階段の断面図（ささら桁）を描画する（マウス指示） [m対応] | `STAIR_MANUAL.md` | `STAIR.lsp` |
| **PointZoom** | PZ | ポリラインの各頂点を順番に拡大表示して確認（×マーク表示） | `PointZoom_MANUAL.md` | `PointZoom.lsp` |
| **PLPT** | PLPT | ポリラインの頂点に点と連番ラベルを作成 | `PLPT_MANUAL.md` | `PLPT.lsp` |
| **PLCSV** | PLCSV | ポリラインの頂点座標をCSV出力（平面直角座標系・3D対応） | `PLCSV_MANUAL.md` | `PLCSV.lsp` |
| **CSVPT** | CSVPT | 座標CSV（点名,X,Y,Z）を読み込んで点(POINT)を一括作成（PLCSVの逆処理） | `CSVPT_MANUAL.md` | `CSVPT.lsp` |
| **SCLFIX** | SCLFIX | 面積値を基準に図形を拡縮 | `SCLFIX_MANUAL.md` | `SCLFIX.lsp` |
| **CONT-OFFSET** | COFF / MOFF / ROFF | 連続オフセット（片側・基準・繰返し）を直感的に行う | `CONT-OFFSET_MANUAL.md` | `CONT-OFFSET.lsp` |

---

## 基本的な使い方

1. AutoCADの作図画面上に `TOOL_MENU.lsp` をドラッグ＆ドロップします（または `APPLOAD` でロード）。
2. コマンドラインに **TOOL** と入力してEnterを押します。
3. 画面上に表示されたメニューから、使いたいツールを選んで「実行」をクリックしてください。

## フォルダ構成

- `*.lsp`: AutoCADで実行するプログラム本体
- `*.dcl`: ダイアログ画面定義ファイル
- `*.ps1`: 高解像度メニューGUI等の補助スクリプト
- `manuals/`: 各ツールの詳細説明書（`*_MANUAL.md`）を格納したアーカイブフォルダ
- `README.md`: 本案内板ファイル
- `CHANGELOG.md`: 変更履歴ファイル
