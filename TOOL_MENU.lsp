;;; ==========================================================================
;;; AutoLISP ツール案内・実行ランチャー (TOOL_MENU.lsp)
;;; コマンド名: TOOL
;;; 概要: 登録されている全AutoLISPツールの一覧確認と直接起動を行います。
;;;       （高解像度・視認性に優れた文字サイズ拡大GUIに対応）
;;; ==========================================================================

(defun c:TOOL (/ dcl_file dcl_id result sel_idx tool_info target_cmd target_file
                 tool_data sel_str is_temp_dcl f full_path ps1_file tmp_data tmp_res
                 ps_cmd ps_exit wsh line use_winform *error*)
  (vl-load-com)

  ;; エラーハンドラ
  (defun *error* (msg)
    (if (and dcl_id (> dcl_id 0)) (unload_dialog dcl_id))
    (if (and is_temp_dcl dcl_file (findfile dcl_file))
      (vl-file-delete dcl_file)
    )
    (if (and tmp_data (findfile tmp_data)) (vl-file-delete tmp_data))
    (if (and tmp_res (findfile tmp_res)) (vl-file-delete tmp_res))
    (if (and msg (not (member msg '("Function cancelled" "quit / exit abort" "quit / exit による中止"))))
      (princ (strcat "\nエラー: " msg))
    )
    (princ)
  )

  ;; プロジェクトフォルダ内のファイル探索補助関数
  (defun get-my-file (fname / found self_path self_dir)
    (setq found (findfile fname))
    (if (and (null found) (setq self_path (findfile "TOOL_MENU.lsp")))
      (progn
        (setq self_dir (vl-filename-directory self_path))
        (if self_dir
          (setq found (findfile (strcat self_dir "\\" fname)))
        )
      )
    )
    (if (null found)
      (setq found (findfile (strcat (getvar "DWGPREFIX") fname)))
    )
    found
  )

  ;; ツールデータの定義
  (setq tool_data
    '(
      ("[TURN]    テキスト角度を線に合わせる"
       "TURN" "TURN.lsp"
       "文字を選択後に線をクリックすることで、文字の角度を線の傾きに合わせます。"
       "文字が逆さまにならないよう自動で天地を補正します (TEXT / MTEXT両対応)。"
       c:TURN)

      ("[STAIRUI] 階段の作図 (ダイアログ画面入力)"
       "STAIRUI" "STAIR_UI.lsp"
       "設定画面で蹴上げ・踏面・段数を入力して階段断面を作成します。"
       "メートル単位 [m] に対応しており、前回入力値を記憶します。"
       c:STAIRUI)

      ("[STAIR]   階段の作図 (マウス向き指定)"
       "STAIR" "STAIR.lsp"
       "基点指示後、マウスを動かして方向を見ながら階段を自動作図します。"
       "5段毎の段数表示、プレビュー表示機能付きです。"
       c:STAIR)

      ("[ROUTE]   車両旋回軌跡の自動作図"
       "ROUTE" "ROUTE.lsp"
       "道路境界線に沿って内輪差を完全回避した車両旋回軌跡を自動作図します。"
       "大型車・10tダンプ等のCSVデータに対応し、車体包絡線とタイヤ軌跡を描きます。"
       c:ROUTE)

      ("[TRACK]   JASO旋回軌跡図の作図"
       "TRACK" "TRACK.lsp"
       "JASO Z 006規格に準拠した役所協議用の自動車旋回軌跡図を作図します。"
       "4大軌跡線（最外端・前輪・後輪・最内端）、車体枠、諸元表を一括生成します。"
       c:TRACK)

      ("[PZ]      ポリライン頂点ズーム確認"
       "PZ" "PointZoom.lsp"
       "選択したポリラインの各頂点を順番にクローズアップ表示します。"
       "画面連動の赤色十字マークが表示され、境界点等のズレを確認できます。"
       c:PZ)

      ("[PLPT]    ポリライン頂点ラベル作成"
       "PLPT" "PLPT.lsp"
       "ポリラインの全頂点に点(POINT)と連番文字 (No.1, No.2...) を自動作成します。"
       "途中でEscキーを押してもCADのオブジェクトスナップは保護されます。"
       c:PLPT)

      ("[PLCSV]   頂点座標CSV出力"
       "PLCSV" "PLCSV.lsp"
       "ポリラインの各頂点座標をCSVファイルへワンクリックで出力します。"
       "土木測量座標系 (X=縦, Y=横) および 3D標高値(Z) に完全対応しています。"
       c:PLCSV)

      ("[CSVPT]   座標CSVから点(POINT)を作成"
       "CSVPT" "CSVPT.lsp"
       "座標CSV (点名,X,Y,Z) を読み込み、CAD上に点(POINT)を一括作成します (PLCSVの逆処理)。"
       "測量座標 (X=縦, Y=横) と3D標高に対応し、任意の点名ラベル記入・自動ズームも可能です。"
       c:CSVPT)

      ("[SCLFIX]  面積・長さ基準スケーリング"
       "SCLFIX" "SCLFIX.lsp"
       "指定した「目標面積」や「目標長さ」に合わせて図形を一括拡大・縮小します。"
       "Ctrl+Z 1回で元の倍率に綺麗に戻すことができます。"
       c:SCLFIX)

      ("[COFF]    逐次オフセット (チェイン)"
       "COFF" "CONT-OFFSET.lsp"
       "新しく引いた線から、さらに次々と連続して平行線をオフセット作図します。"
       "道路幅員や法面小段などの連続作図に最適です。"
       c:COFF)

      ("[MOFF]    マルチオフセット (基準線から複数)"
       "MOFF" "CONT-OFFSET.lsp"
       "1本の基準線から「3m、5m、10m」など複数の距離へ一度にオフセットします。"
       "測点の幅出しや離れ線の作図を効率化できます。"
       c:MOFF)

      ("[ROFF]    リピートオフセット (同距離の反復)"
       "ROFF" "CONT-OFFSET.lsp"
       "同じオフセット距離のまま、クリックするだけで連続して平行線を作図します。"
       "等間隔の側溝や区画線の作図に便利です。"
       c:ROFF)
     )
  )

  ;; =========================================================================
  ;; 1. 大文字で見やすい Windows Forms GUI の起動試行
  ;; =========================================================================
  (setq ps1_file (get-my-file "TOOL_MENU.ps1"))
  (setq use_winform nil)

  (setq wsh (vl-catch-all-apply 'vlax-create-object '("WScript.Shell")))
  (if (vl-catch-all-error-p wsh)
    (setq wsh nil)
  )

  (if (and ps1_file wsh)
    (progn
      ;; 一時ファイルのパス生成
      (setq tmp_data (vl-filename-mktemp "tool_data.txt"))
      (setq tmp_res  (vl-filename-mktemp "tool_res.txt"))
      (if (findfile tmp_res) (vl-file-delete tmp_res))

      ;; ツールデータを行形式で安全に書き出し (エスケープ不要・ダメ文字完全回避)
      (setq f (open tmp_data "w"))
      (if f
        (progn
          (foreach item tool_data
            (write-line "---TOOL_START---" f)
            (write-line (nth 0 item) f)
            (write-line (nth 1 item) f)
            (write-line (nth 2 item) f)
            (write-line (nth 3 item) f)
            (write-line (nth 4 item) f)
          )
          (close f)

          ;; PowerShellスクリプトを非表示・同期実行
          (setq ps_cmd
            (strcat
              "powershell.exe -NoProfile -ExecutionPolicy Bypass -WindowStyle Hidden -File \""
              ps1_file "\" -DataPath \"" tmp_data "\" -ResultPath \"" tmp_res "\""
            )
          )
          (setq ps_exit (vl-catch-all-apply 'vlax-invoke-method (list wsh 'Run ps_cmd 0 :vlax-true)))
          (vlax-release-object wsh)
          (setq wsh nil)

          ;; PowerShellが終了コード0で正常終了した場合のみWinForms結果を採用（失敗時はDCLへフォールバック）
          (if (and (not (vl-catch-all-error-p ps_exit)) (= ps_exit 0))
            (progn
              (setq use_winform T)
              (if (findfile tmp_res)
                (progn
                  (setq f (open tmp_res "r"))
                  (if f
                    (progn
                      (setq line (read-line f))
                      (close f)
                      (if (and line (/= line ""))
                        (progn
                          (setq sel_idx (atoi line))
                          (setq result 1)
                        )
                        (setq result 0)
                      )
                    )
                    (setq result 0)
                  )
                  (vl-file-delete tmp_res)
                )
                ;; 正常終了かつ結果ファイルなし＝Escまたは閉じるボタンで終了
                (setq result 0)
              )
            )
            (if (findfile tmp_res) (vl-file-delete tmp_res))
          )
        )
      )
      (if (and tmp_data (findfile tmp_data)) (vl-file-delete tmp_data))
    )
  )

  ;; =========================================================================
  ;; 2. フォールバック: 標準DCLダイアログ（PowerShellが使えない場合の安全策）
  ;; =========================================================================
  (if (not use_winform)
    (progn
      (setq dcl_file (get-my-file "TOOL_MENU.dcl"))
      (setq is_temp_dcl nil)

      (if (not dcl_file)
        (progn
          (setq dcl_file (vl-filename-mktemp "tool_menu.dcl"))
          (setq f (open dcl_file "w"))
          (write-line "tool_menu_dialog : dialog {" f)
          (write-line "  label = \"AutoLISP ツール案内・実行メニュー\";" f)
          (write-line "  spacer;" f)
          (write-line "  : column {" f)
          (write-line "    : text { label = \"使いたいツールを選択して「実行」を押すか、ダブルクリックしてください:\"; }" f)
          (write-line "    : list_box { key = \"tool_list\"; width = 68; height = 12; allow_accept = true; }" f)
          (write-line "    : boxed_column { label = \"選択したツールの詳細\";" f)
          (write-line "      : text { key = \"tool_cmd\"; width = 65; }" f)
          (write-line "      : text { key = \"tool_desc1\"; width = 65; }" f)
          (write-line "      : text { key = \"tool_desc2\"; width = 65; }" f)
          (write-line "    }" f)
          (write-line "  }" f)
          (write-line "  spacer;" f)
          (write-line "  : row { fixed_width = true; alignment = centered;" f)
          (write-line "    : button { label = \"実 行 (Run)\"; key = \"run_btn\"; is_default = true; width = 14; }" f)
          (write-line "    : button { label = \"閉じる (Close)\"; key = \"cancel\"; is_cancel = true; width = 14; }" f)
          (write-line "  }" f)
          (write-line "}" f)
          (close f)
          (setq is_temp_dcl T)
        )
      )

      (setq dcl_id (load_dialog dcl_file))
      (if (not (new_dialog "tool_menu_dialog" dcl_id))
        (progn
          (if is_temp_dcl (vl-file-delete dcl_file))
          (princ "\nエラー: ダイアログの初期化に失敗しました。")
          (exit)
        )
      )

      (start_list "tool_list")
      (foreach item tool_data
        (add_list (car item))
      )
      (end_list)

      (defun update_tool_desc (idx / item)
        (if (and (>= idx 0) (< idx (length tool_data)))
          (progn
            (setq item (nth idx tool_data))
            (set_tile "tool_cmd"   (strcat "【コマンド名: " (nth 1 item) "】  ファイル: " (nth 2 item)))
            (set_tile "tool_desc1" (nth 3 item))
            (set_tile "tool_desc2" (nth 4 item))
          )
        )
      )

      (setq sel_idx 0)
      (set_tile "tool_list" "0")
      (update_tool_desc 0)

      (action_tile "tool_list"
        "(setq sel_str $value)
         (if sel_str
           (progn
             (setq sel_idx (atoi sel_str))
             (update_tool_desc sel_idx)
             (if (= $reason 4)
               (done_dialog 1)
             )
           )
         )"
      )

      (action_tile "run_btn" "(done_dialog 1)")
      (action_tile "cancel" "(done_dialog 0)")

      (setq result (start_dialog))
      (unload_dialog dcl_id)
      (setq dcl_id nil)

      (if is_temp_dcl (vl-file-delete dcl_file))
    )
  )

  ;; =========================================================================
  ;; 3. 「実 行」が選択された場合の処理（コマンド起動）
  ;; =========================================================================
  (if (= result 1)
    (progn
      (setq tool_info (nth sel_idx tool_data))
      (setq target_cmd  (nth 1 tool_info))
      (setq target_file (nth 2 tool_info))

      (princ (strcat "\n>>> 「" target_cmd "」(" target_file ") を起動します...\n"))

      ;; ファイルが未ロードの場合は自動ロード
      (if (not (eval (nth 5 tool_info)))
        (progn
          (setq full_path (get-my-file target_file))
          (if full_path
            (load full_path)
            (princ (strcat "\n注意: " target_file " が見つかりませんでした。"))
          )
        )
      )

      ;; コマンドの直接呼び出し
      (if (eval (nth 5 tool_info))
        (apply (nth 5 tool_info) '())
        (princ (strcat "\nエラー: コマンド " target_cmd " を呼び出せませんでした。"))
      )
    )
  )

  (*error* nil)
  (princ)
)

(princ "\nAutoLISP利用案内・実行メニュー 'TOOL' がロードされました。(コマンド: TOOL)")
(princ)
