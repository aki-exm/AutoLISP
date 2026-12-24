;|
  CSVPT.lsp - 座標CSV読み込み・点作成スクリプト (PLCSVの逆処理)

  概要:
  CSVファイル（点名,X,Y,Z）を読み込み、AutoCAD上に点(POINT)を一括作成します。
  PLCSV.lsp の出力形式および土木測量の慣習に合わせ、
  CSVの2列目(X:北・縦)をCADのY座標、3列目(Y:東・横)をCADのX座標として配置します。
  実行時に点名ラベル（TEXT）の同時記入の有無も選択できます（既定: 点のみ）。

  コマンド: CSVPT
|;

(defun csvpt:strip-bom (s)
  (if (and s
           (>= (strlen s) 3)
           (= (substr s 1 3) (strcat (chr 239) (chr 187) (chr 191))))
    (substr s 4)
    s
  )
)

(defun csvpt:split-csv (line / i len ch nxt in-q cur res)
  (setq i 1
        len (strlen line)
        in-q nil
        cur ""
        res '())
  (while (<= i len)
    (setq ch (substr line i 1))
    (cond
      ((= ch "\"")
       (if (and in-q (< i len) (= (substr line (1+ i) 1) "\""))
         (progn
           (setq cur (strcat cur "\""))
           (setq i (1+ i))
         )
         (setq in-q (not in-q))
       )
      )
      ((and (= ch ",") (not in-q))
       (setq res (cons (vl-string-trim " \t\r" cur) res))
       (setq cur "")
      )
      (t
       (setq cur (strcat cur ch))
      )
    )
    (setq i (1+ i))
  )
  (setq res (cons (vl-string-trim " \t\r" cur) res))
  (reverse res)
)

(defun csvpt:parse-row (cols / pt-name sx-str sy-str z-str sx sy sz)
  (if (>= (length cols) 3)
    (progn
      (setq pt-name (nth 0 cols)
            sx-str  (nth 1 cols)
            sy-str  (nth 2 cols)
            z-str   (if (>= (length cols) 4) (nth 3 cols) ""))
      (setq sx (if (/= sx-str "") (distof sx-str 2) nil))
      (setq sy (if (/= sy-str "") (distof sy-str 2) nil))
      (if (and sx sy)
        (progn
          (setq sz (if (and z-str (/= z-str "")) (distof z-str 2) 0.0))
          (if (null sz) (setq sz 0.0))
          ;; 土木測量座標(X=縦, Y=横) -> CAD座標(X=測量Y, Y=測量X, Z=標高)
          (list pt-name sy sx sz)
        )
        nil
      )
    )
    nil
  )
)

(defun c:CSVPT (/ *error* doc target-space oldecho undo-started
                  csv-path file line line-no cols parsed rows
                  skipped-data ans add-label zans text-h
                  row pt-name cad-x cad-y cad-z pt text-p
                  min-x min-y max-x max-y span margin)
  (vl-load-com)

  ;; ================================
  ;; エラーハンドラ（安全復元）
  ;; ================================
  (defun *error* (msg)
    (if file
      (progn
        (close file)
        (setq file nil)
      )
    )
    (if (and undo-started doc)
      (progn
        (vla-EndUndoMark doc)
        (setq undo-started nil)
      )
    )
    (if oldecho (setvar "CMDECHO" oldecho))
    (if (and msg (not (member msg '("Function cancelled" "quit / exit abort" "quit / exit による中止"))))
      (princ (strcat "\nエラー: " msg))
    )
    (princ)
  )

  (setq doc (vla-get-ActiveDocument (vlax-get-acad-object)))
  (setq target-space (vla-get-Block (vla-get-ActiveLayout doc)))
  (setq oldecho (getvar "CMDECHO"))
  (setvar "CMDECHO" 0)

  ;; 1. 読み込むCSVファイルの選択
  (setq csv-path (getfiled "座標CSVファイルを選択" "" "csv" 0))

  (if (not csv-path)
    (princ "\nキャンセルされました。")
    (progn
      ;; 2. CSVの読み込みと座標データ解析
      (setq file (open csv-path "r"))
      (if (not file)
        (princ "\nエラー: CSVファイルを開けませんでした。")
        (progn
          (setq rows '()
                line-no 0
                skipped-data 0)
          (while (setq line (read-line file))
            (setq line-no (1+ line-no))
            (if (= line-no 1)
              (setq line (csvpt:strip-bom line))
            )
            (setq line (vl-string-trim " \t\r" line))
            (if (/= line "")
              (progn
                (setq cols (csvpt:split-csv line))
                (setq parsed (csvpt:parse-row cols))
                (if parsed
                  (setq rows (cons parsed rows))
                  ;; 1行目はヘッダー行としてスキップ、2行目以降の不正行のみカウント
                  (if (> line-no 1)
                    (setq skipped-data (1+ skipped-data))
                  )
                )
              )
            )
          )
          (close file)
          (setq file nil)
          (setq rows (reverse rows))

          (if (= (length rows) 0)
            (princ "\nエラー: 読み込み可能な座標データが見つかりませんでした（形式: 点名,X,Y,Z）。")
            (progn
              ;; 3. 点名ラベル記入の有無を確認（既定: いいえ = 点のみ）
              (initget "Yes No")
              (setq ans (getkword "\n点名ラベルも記入しますか? [はい(Y)/いいえ(N)] <N>: "))
              (setq add-label (= ans "Yes"))

              ;; 文字高さの取得
              (setq text-h (getvar "TEXTSIZE"))
              (if (or (null text-h) (<= text-h 0.0))
                (setq text-h 1.0)
              )

              ;; 4. 点（および任意の点名ラベル）の一括作成
              (vla-StartUndoMark doc)
              (setq undo-started T)

              (foreach row rows
                (setq pt-name (nth 0 row)
                      cad-x   (nth 1 row)
                      cad-y   (nth 2 row)
                      cad-z   (nth 3 row)
                      pt      (list cad-x cad-y cad-z))

                ;; 点(POINT)の作成（OSNAPの影響を受けない entmake を使用）
                (entmake (list '(0 . "POINT") (cons 10 pt)))

                ;; 任意の点名ラベル作成（ActiveXで固定文字高さスタイルでも安定作図）
                (if (and add-label pt-name (/= pt-name ""))
                  (progn
                    (setq text-p (list (+ cad-x text-h) (+ cad-y text-h) cad-z))
                    (vla-addText target-space pt-name (vlax-3d-point text-p) text-h)
                  )
                )

                ;; 範囲（バウンディングボックス）の更新
                (if (null min-x)
                  (setq min-x cad-x max-x cad-x min-y cad-y max-y cad-y)
                  (progn
                    (if (< cad-x min-x) (setq min-x cad-x))
                    (if (> cad-x max-x) (setq max-x cad-x))
                    (if (< cad-y min-y) (setq min-y cad-y))
                    (if (> cad-y max-y) (setq max-y cad-y))
                  )
                )
              )

              (vla-EndUndoMark doc)
              (setq undo-started nil)

              ;; 5. 完了報告
              (princ (strcat "\n完了: 合計 " (itoa (length rows)) " 個の点"
                             (if add-label "と点名ラベル" "")
                             "を作成しました（測量座標 X=縦, Y=横 として変換）。"))
              (if (> skipped-data 0)
                (princ (strcat "\n注意: 数値として解釈できない " (itoa skipped-data) " 行をスキップしました。"))
              )
              (if (or (= (getvar "PDMODE") 0) (= (getvar "PDMODE") 1))
                (princ "\nヒント: 点が見えにくい場合は、コマンド「PTYPE」で点のスタイルを変更してください。")
              )

              ;; 6. 作成した点の範囲へ自動ズーム（任意・既定: はい）
              (initget "Yes No")
              (setq zans (getkword "\n作成した点の範囲へズームしますか? [はい(Y)/いいえ(N)] <Y>: "))
              (if (or (null zans) (= zans "Yes"))
                (progn
                  (setq span (max (- max-x min-x) (- max-y min-y)))
                  (setq margin (if (> span 0.0) (* span 0.15) 5.0))
                  (vl-catch-all-apply
                    'vla-ZoomWindow
                    (list
                      (vlax-get-acad-object)
                      (vlax-3d-point (list (- min-x margin) (- min-y margin) 0.0))
                      (vlax-3d-point (list (+ max-x margin) (+ max-y margin) 0.0))
                    )
                  )
                )
              )
            )
          )
        )
      )
    )
  )

  (*error* nil)
  (princ)
)

(princ "\nコマンド CSVPT がロードされました。")
(princ)
