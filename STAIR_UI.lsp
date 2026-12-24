;;; ==========================================================================
;;; 階段断面図作成プログラム [ダイアログ版] (STAIR_UI.lsp) [メートル単位対応]
;;; コマンド名: STAIRUI
;;; 概要: ダイアログ画面で寸法や方向を設定し、階段を作図します。
;;; ==========================================================================

(defun c:STAIRUI (/ acad_obj doc old_error *error*
                    dcl_file dcl_id result is_temp_dcl f
                    rise tread num down five dir_mode
                    pt1 sign dir loop data code pt_mouse
                    pt_current pt_next i plist txt_list
                    txt_h pt_txt item halign
                    old_osmode old_cmdecho undo_started)
  (vl-load-com)
  (setq acad_obj (vlax-get-acad-object))
  (setq doc (vla-get-ActiveDocument acad_obj))

  ;; ================================
  ;; エラーハンドラ（コマンド完全不使用で100%安全に復元）
  ;; ================================
  (setq old_error *error*)
  (defun *error* (msg)
    (if undo_started
      (vla-EndUndoMark doc)
    )
    (if (and dcl_id (> dcl_id 0)) (unload_dialog dcl_id))
    (if (and is_temp_dcl dcl_file (findfile dcl_file))
      (vl-file-delete dcl_file)
    )
    (if old_osmode (setvar "OSMODE" old_osmode))
    (if old_cmdecho (setvar "CMDECHO" old_cmdecho))
    (redraw)
    (if (and msg (not (member msg '("Function cancelled" "quit / exit abort" "quit / exit による中止" "関数は取り消されました"))))
      (princ (strcat "\nエラー: " msg))
    )
    (setq *error* old_error)
    (princ)
  )

  ;; システム変数の保存
  (setq old_osmode (getvar "OSMODE"))
  (setq old_cmdecho (getvar "CMDECHO"))
  (setvar "CMDECHO" 0)

  ;; ==============================
  ;; 前回値の読み込み（環境変数）[メートル単位: 0.20m, 0.30m]
  ;; ==============================
  (setq rise     (atof (if (getenv "STAIR_RISE")     (getenv "STAIR_RISE")     "0.20")))
  (setq tread    (atof (if (getenv "STAIR_TREAD")    (getenv "STAIR_TREAD")    "0.30")))
  (setq num      (atoi (if (getenv "STAIR_NUM")      (getenv "STAIR_NUM")      "15")))
  (setq down     (= (getenv "STAIR_DOWN") "1"))
  (setq five     (if (getenv "STAIR_FIVE")
                     (= (getenv "STAIR_FIVE") "1")
                     T))
  (setq dir_mode (if (getenv "STAIR_DIR_MODE")
                     (getenv "STAIR_DIR_MODE")
                     "mouse"))

  ;; 旧ミリ単位（10以上）が残っている場合はメートル値に補正
  (if (or (<= rise 0.0) (> rise 10.0)) (setq rise 0.20))
  (if (or (<= tread 0.0) (> tread 10.0)) (setq tread 0.30))
  (if (< num 1) (setq num 15))
  (if (not (member dir_mode '("mouse" "right" "left"))) (setq dir_mode "mouse"))

  ;; ==============================
  ;; DCLファイルの検索（3段階の安全策）
  ;; ==============================
  (setq dcl_file (findfile "STAIR_UI.dcl"))
  (if (not dcl_file)
    (setq dcl_file (findfile (strcat (getvar "DWGPREFIX") "STAIR_UI.dcl")))
  )
  (setq is_temp_dcl nil)

  ;; 見つからない場合は一時DCLを自動生成
  (if (not dcl_file)
    (progn
      (setq dcl_file (vl-filename-mktemp "stair_ui.dcl"))
      (setq f (open dcl_file "w"))
      (write-line "stair_dialog : dialog {" f)
      (write-line "  label = \"階段設定 [メートル単位]\";" f)
      (write-line "  spacer;" f)
      (write-line "  : column {" f)
      (write-line "    : boxed_column {" f)
      (write-line "      label = \"寸法設定\";" f)
      (write-line "      : edit_box { label = \"蹴上げ (Rise) [m]\"; key = \"rise\"; edit_width = 10; }" f)
      (write-line "      : edit_box { label = \"踏面 (Tread) [m]\"; key = \"tread\"; edit_width = 10; }" f)
      (write-line "      : edit_box { label = \"段数 (Number)\"; key = \"num\"; edit_width = 10; }" f)
      (write-line "    }" f)
      (write-line "    : boxed_radio_column {" f)
      (write-line "      label = \"作図方向\"; key = \"dir_mode\";" f)
      (write-line "      : radio_button { label = \"画面指示（マウスで方向を決定）\"; key = \"dir_mouse\"; }" f)
      (write-line "      : radio_button { label = \"右向き（右上がり／右下り）\"; key = \"dir_right\"; }" f)
      (write-line "      : radio_button { label = \"左向き（左上がり／左下り）\"; key = \"dir_left\"; }" f)
      (write-line "    }" f)
      (write-line "    : boxed_column {" f)
      (write-line "      label = \"オプション\";" f)
      (write-line "      : toggle { label = \"下り階段\"; key = \"down\"; }" f)
      (write-line "      : toggle { label = \"5段毎に段数表示\"; key = \"five\"; }" f)
      (write-line "    }" f)
      (write-line "  }" f)
      (write-line "  spacer;" f)
      (write-line "  ok_cancel;" f)
      (write-line "}" f)
      (close f)
      (setq is_temp_dcl T)
    )
  )

  (setq dcl_id (load_dialog dcl_file))
  (if (not (new_dialog "stair_dialog" dcl_id))
    (progn
      (if is_temp_dcl (vl-file-delete dcl_file))
      (princ "\nエラー: ダイアログの初期化に失敗しました。")
      (if old_osmode (setvar "OSMODE" old_osmode))
      (if old_cmdecho (setvar "CMDECHO" old_cmdecho))
      (setq *error* old_error)
      (princ)
    )
    (progn
      ;; ダイアログへ初期値を反映（小数点以下2桁表示）
      (set_tile "rise"  (rtos rise 2 2))
      (set_tile "tread" (rtos tread 2 2))
      (set_tile "num"   (itoa num))
      (set_tile "down"  (if down "1" "0"))
      (set_tile "five"  (if five "1" "0"))
      (set_tile (strcat "dir_" dir_mode) "1")

      ;; OKボタン処理（入力値バリデーション付き）
      (action_tile "accept"
        "(progn
            (setq rise  (distof (vl-string-trim \" \\t\" (get_tile \"rise\")) 2))
            (setq tread (distof (vl-string-trim \" \\t\" (get_tile \"tread\")) 2))
            (setq num   (atoi (vl-string-trim \" \\t\" (get_tile \"num\"))))
            (if (or (null rise) (<= rise 0.0) (null tread) (<= tread 0.0) (< num 1))
              (alert \"蹴上げ・踏面は 0 より大きい半角数値、段数は 1 以上の整数を入力してください。\")
              (progn
                (setq down  (= (get_tile \"down\") \"1\"))
                (setq five  (= (get_tile \"five\") \"1\"))
                (cond
                  ((= (get_tile \"dir_right\") \"1\") (setq dir_mode \"right\"))
                  ((= (get_tile \"dir_left\") \"1\")  (setq dir_mode \"left\"))
                  (t                                  (setq dir_mode \"mouse\"))
                )

                ;; 設定値を環境変数へ保存
                (setenv \"STAIR_RISE\"     (rtos rise 2 4))
                (setenv \"STAIR_TREAD\"    (rtos tread 2 4))
                (setenv \"STAIR_NUM\"      (itoa num))
                (setenv \"STAIR_DOWN\"     (if down \"1\" \"0\"))
                (setenv \"STAIR_FIVE\"     (if five \"1\" \"0\"))
                (setenv \"STAIR_DIR_MODE\" dir_mode)

                (done_dialog 1)
              )
            )
         )"
      )

      (action_tile "cancel" "(done_dialog 0)")

      (setq result (start_dialog))
      (unload_dialog dcl_id)
      (setq dcl_id nil)
      (if is_temp_dcl (vl-file-delete dcl_file))

      (if (= result 1)
        (progn
          ;; ==============================
          ;; 作図処理
          ;; ==============================
          (setq pt1 (getpoint "\n階段の開始点（基点）を指定: "))
          (if pt1
            (progn
              (if down (setq rise (- (abs rise))) (setq rise (abs rise)))

              ;; 方向決定（画面指示 または 固定向き）
              (cond
                ((= dir_mode "right")
                 (setq sign 1.0 dir "右"))
                ((= dir_mode "left")
                 (setq sign -1.0 dir "左"))
                (t
                 ;; マウス画面指示モード（リアルタイムプレビュー）
                 (princ "\nマウスを動かして方向を決定し、クリックで確定: ")
                 (setq sign 1.0 dir "右")
                 (setq loop t)
                 (while loop
                   (setq data (grread t 13 0))
                   (setq code (car data))
                   (setq pt_mouse (cadr data))

                   (cond
                     ((and (member code '(3 5)) (listp pt_mouse))
                      (redraw)

                      (if (> (car pt_mouse) (car pt1))
                        (setq sign 1.0 dir "右")
                        (setq sign -1.0 dir "左")
                      )

                      (setq pt_current pt1)

                      (repeat num
                        ;; 垂直線
                        (setq pt_next (list (car pt_current)
                                            (+ (cadr pt_current) rise)
                                            0.0))
                        (grdraw pt_current pt_next 1 1)
                        (setq pt_current pt_next)

                        ;; 水平線
                        (setq pt_next (list (+ (car pt_current) (* tread sign))
                                            (cadr pt_current)
                                            0.0))
                        (grdraw pt_current pt_next 1 1)
                        (setq pt_current pt_next)
                      )

                      (if (= code 3) (setq loop nil)) ; 左クリックで向き確定
                     )
                     ((member code '(2 25))           ; キー押下・右クリックでキャンセル
                      (setq loop nil pt1 nil)
                     )
                   )
                 )
                 (redraw)
                )
              )

              ;; 確定された場合のみ作図実行
              (if pt1
                (progn
                  ;; UNDOグループ開始
                  (vla-StartUndoMark doc)
                  (setq undo_started T)

                  (setq txt_h (/ (abs rise) 3.0))

                  ;; 頂点リストおよび段数テキスト座標の算出
                  (setq pt_current (list (car pt1) (cadr pt1)))
                  (setq plist (list pt_current))
                  (setq txt_list nil)
                  (setq i 1)

                  (while (<= i num)
                    ;; 垂直頂点
                    (setq pt_next (list (car pt_current) (+ (cadr pt_current) rise)))
                    (setq plist (cons pt_next plist))
                    (setq pt_current pt_next)

                    ;; 段数表示の座標
                    (if (or (= i 1)
                            (= i num)
                            (and five (= (rem i 5) 0)))
                      (setq txt_list (cons (list i
                                                 (- (car pt_current) (* txt_h 0.5 sign))
                                                 (+ (cadr pt_current) (* txt_h 0.2)))
                                           txt_list))
                    )

                    ;; 水平頂点
                    (setq pt_next (list (+ (car pt_current) (* tread sign)) (cadr pt_current)))
                    (setq plist (cons pt_next plist))
                    (setq pt_current pt_next)

                    (setq i (1+ i))
                  )

                  (setq plist (reverse plist))

                  ;; ポリラインの確実な一括生成 (entmake)
                  (entmake
                    (append
                      (list
                        '(0 . "LWPOLYLINE")
                        '(100 . "AcDbEntity")
                        '(100 . "AcDbPolyline")
                        (cons 90 (length plist))
                        '(70 . 0)
                      )
                      (mapcar '(lambda (p) (cons 10 (list (car p) (cadr p)))) plist)
                    )
                  )

                  ;; 段数テキストの一括生成 (entmake)
                  ;; 右向き時は右下合わせ(72=2, 73=1)、左向き時は左下合わせ(72=0, 73=1)
                  (setq halign (if (> sign 0) 2 0))
                  (foreach item txt_list
                    (setq i (car item))
                    (setq pt_txt (list (cadr item) (caddr item) 0.0))
                    (entmake
                      (list
                        '(0 . "TEXT")
                        '(100 . "AcDbEntity")
                        '(100 . "AcDbText")
                        (cons 10 pt_txt)
                        (cons 11 pt_txt)
                        (cons 40 txt_h)
                        (cons 1 (itoa i))
                        (cons 7 (getvar "TEXTSTYLE"))
                        (cons 72 halign)
                        (cons 73 1) ; Bottom
                      )
                    )
                  )

                  ;; UNDOグループ終了
                  (vla-EndUndoMark doc)
                  (setq undo_started nil)

                  (princ (strcat "\n階段（" dir "向き、" (itoa num) "段）を作図しました。(コマンド: STAIRUI)"))
                )
                (princ "\n階段の作成を中止しました。")
              )
            )
            (princ "\n階段の作成を中止しました。")
          )
        )
        (princ "\nキャンセルされました。")
      )

      ;; 正常終了時の復元
      (if old_osmode (setvar "OSMODE" old_osmode))
      (if old_cmdecho (setvar "CMDECHO" old_cmdecho))
      (setq *error* old_error)
      (princ)
    )
  )
)

(princ "\n階段ダイアログ作成コマンド 'STAIRUI' [メートル単位対応] がロードされました。")
(princ)