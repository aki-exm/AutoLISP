;;; ==========================================================================
;;; 階段断面図作成プログラム (STAIR.lsp) [メートル単位対応]
;;; プレビュー & 段数記入機能付き
;;; 途中キャンセルでも環境を確実に復元する安全版
;;; ==========================================================================

;; グローバル変数でデフォルト値を管理 (メートル単位: 蹴上げ0.20m, 踏面0.30m)
(if (or (null *stair_default_rise*) (<= *stair_default_rise* 0.0) (> *stair_default_rise* 10.0))
  (setq *stair_default_rise* 0.20)
)
(if (or (null *stair_default_tread*) (<= *stair_default_tread* 0.0) (> *stair_default_tread* 10.0))
  (setq *stair_default_tread* 0.30)
)
(if (or (null *stair_default_num*) (< *stair_default_num* 1))
  (setq *stair_default_num* 15)
)

(defun c:STAIR (/ acad_obj doc old_error *error* pt1 rise tread num dir i pt_current pt_next loop 
                  data code pt_mouse sign old_osmode old_cmdecho 
                  txt_h pt_txt text_points item pt_base undo_started plist)
  (vl-load-com)
  (setq acad_obj (vlax-get-acad-object))
  (setq doc (vla-get-ActiveDocument acad_obj))

  ;; ================================
  ;; エラーハンドラ（コマンド不使用で安全復元）
  ;; ================================
  (setq old_error *error*)
  (defun *error* (msg)
    (if undo_started
      (vla-EndUndoMark doc)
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

  ;; ----------------
  ;; システム変数保存
  ;; ----------------
  (setq old_osmode (getvar "OSMODE"))
  (setq old_cmdecho (getvar "CMDECHO"))
  (setvar "CMDECHO" 0)

  ;; ----------------
  ;; 1. 基点
  ;; ----------------
  (setq pt1 (getpoint "\n階段の開始点（基点）を指定: "))
  (if (null pt1)
    (progn
      (princ "\n階段の作成を中止しました。")
      (if old_osmode (setvar "OSMODE" old_osmode))
      (if old_cmdecho (setvar "CMDECHO" old_cmdecho))
      (setq *error* old_error)
      (princ)
    )
    (progn
      ;; ----------------
      ;; 2. 蹴上げ (m)
      ;; ----------------
      (initget 6) ; ゼロと負の値を許可しない
      (setq rise (getdist pt1 (strcat "\n蹴上げの高さ (Rise) [m] を入力 <" (rtos *stair_default_rise* 2 2) ">: ")))
      (if (null rise)
        (setq rise *stair_default_rise*)
      )
      (setq *stair_default_rise* rise)

      ;; ----------------
      ;; 3. 踏面 (m)
      ;; ----------------
      (initget 6) ; ゼロと負の値を許可しない
      (setq tread (getdist pt1 (strcat "\n踏面の幅 (Tread) [m] を入力 <" (rtos *stair_default_tread* 2 2) ">: ")))
      (if (null tread)
        (setq tread *stair_default_tread*)
      )
      (setq *stair_default_tread* tread)

      ;; ----------------
      ;; 4. 段数
      ;; ----------------
      (initget 6) ; ゼロと負の値を許可しない
      (setq num (getint (strcat "\n段数 (Numbers) を入力 <" (itoa *stair_default_num*) ">: ")))
      (if (null num)
        (setq num *stair_default_num*)
      )
      (setq *stair_default_num* num)

      ;; ----------------
      ;; 5. 方向プレビュー
      ;; ----------------
      (princ "\nマウスを動かして方向を決定し、クリックで確定: ")

      (setq sign 1.0 dir "Right")
      (setq loop t)
      (while loop
        (setq data (grread t 13 0))
        (setq code (car data))
        (setq pt_mouse (cadr data))

        (cond
          ((and (member code '(3 5)) (listp pt_mouse))
           (redraw)

           (if (> (car pt_mouse) (car pt1))
             (setq sign 1.0 dir "Right")
             (setq sign -1.0 dir "Left")
           )

           (setq pt_current pt1)

           (repeat num
             ;; 垂直
             (setq pt_next (list (car pt_current)
                                 (+ (cadr pt_current) rise)
                                 (if (caddr pt_current) (caddr pt_current) 0.0)))
             (grdraw pt_current pt_next 1 1)
             (setq pt_current pt_next)

             ;; 水平
             (setq pt_next (list (+ (car pt_current) (* tread sign))
                                 (cadr pt_current)
                                 (if (caddr pt_current) (caddr pt_current) 0.0)))
             (grdraw pt_current pt_next 1 1)
             (setq pt_current pt_next)
           )

           (if (= code 3) (setq loop nil)) ; 左クリック確定
          )
          ((member code '(2 25))           ; キー押下・右クリックでキャンセル
           (setq loop nil pt1 nil)
          )
        )
      )

      (redraw)

      (if pt1
        (progn
          ;; ----------------
          ;; 描画設定 & UNDOグループ開始
          ;; ----------------
          (vla-StartUndoMark doc)
          (setq undo_started T)

          (setq txt_h (/ rise 3.0))

          ;; ----------------
          ;; 頂点座標と段数番号の算出
          ;; ----------------
          (setq pt_current (list (car pt1) (cadr pt1)))
          (setq plist (list pt_current))
          (setq text_points nil)
          (setq i 1)

          (while (<= i num)
            ;; 垂直頂点
            (setq pt_next (list (car pt_current) (+ (cadr pt_current) rise)))
            (setq plist (cons pt_next plist))
            (setq pt_current pt_next)

            ;; 段数記入用の座標保存
            (if (or (= i 1) (= i num) (= (rem i 5) 0))
              (setq text_points (cons (list i pt_current) text_points))
            )

            ;; 水平頂点
            (setq pt_next (list (+ (car pt_current) (* tread sign)) (cadr pt_current)))
            (setq plist (cons pt_next plist))
            (setq pt_current pt_next)

            (setq i (1+ i))
          )

          (setq plist (reverse plist))

          ;; ----------------
          ;; ポリライン生成 (entmake)
          ;; ----------------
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

          ;; ----------------
          ;; 段数記入 (entmake)
          ;; ----------------
          (foreach item text_points
            (setq i (car item))
            (setq pt_base (cadr item))
            (setq pt_txt
              (list (+ (car pt_base) (* tread 0.2 sign))
                    (- (cadr pt_base) (* txt_h 0.2))
                    0.0))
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
                (cons 72 1) ; Center
                (cons 73 3) ; Top -> TC (中央上合わせ)
              )
            )
          )

          ;; ----------------
          ;; UNDOグループ終了
          ;; ----------------
          (vla-EndUndoMark doc)
          (setq undo_started nil)

          (princ (strcat "\n階段（" dir "方向、" (itoa num)
                         "段）の作成と番号記入が完了しました。"))
        )
        (princ "\n階段の作成を中止しました。")
      )

      ;; ----------------
      ;; 正常終了時復元
      ;; ----------------
      (if old_osmode (setvar "OSMODE" old_osmode))
      (if old_cmdecho (setvar "CMDECHO" old_cmdecho))
      (setq *error* old_error)
      (princ)
    )
  )
)

(princ "\n階段作成コマンド 'STAIR' [メートル単位対応] がロードされました。")
(princ)