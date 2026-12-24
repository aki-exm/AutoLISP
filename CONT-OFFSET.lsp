;;; ==========================================================================
;;; 連続オフセットツールセット (CONT-OFFSET.lsp)
;;; --------------------------------------------------------------------------
;;; 1. COFF   : 逐次オフセット（ActiveX高速描画・方向自動追従＆前回値記憶）
;;; 2. MOFF   : 基準線からの累積距離でオフセット
;;; 3. ROFF   : 固定距離で連続オフセット
;;; ==========================================================================

;;; グローバル変数（前回値記憶用）
(if (or (null *COFF_LAST_DIST*) (<= *COFF_LAST_DIST* 0))
  (setq *COFF_LAST_DIST* 1.0)
)

;;; --------------------------------------------------------------------------
;;; 1. COFF (チェイン・オフセット) : 逐次オフセット (ActiveX刷新版)
;;; --------------------------------------------------------------------------
(defun c:COFF (/ ent_sel ent pick_pt dist side side_wcs vla_obj cur_vla
                 inp continue_loop sign res obj1
                 p_old p_new vx_off vy_off vx_clk vy_clk dot
                 undo_doc *error*)
  (vl-load-com)

  ;; エラーハンドラ
  (defun *error* (msg)
    (if undo_doc (vla-EndUndoMark undo_doc))
    (if (and msg (not (member msg '("Function cancelled" "quit / exit abort" "quit / exit による中断"))))
      (princ (strcat "\nエラー: " msg))
    )
    (princ)
  )

  (setq ent_sel (entsel "\nオフセットする図形を選択: "))
  (if ent_sel
    (progn
      (setq ent (car ent_sel)
            pick_pt (cadr ent_sel))

      ;; 対象オブジェクトを VLA オブジェクトに変換
      (setq vla_obj (vlax-ename->vla-object ent))

      ;; オフセット可能なオブジェクトか検証
      (if (vlax-method-applicable-p vla_obj 'Offset)
        (progn
          (setq undo_doc (vla-get-ActiveDocument (vlax-get-acad-object)))
          (vla-StartUndoMark undo_doc)

          ;; 1回目の距離入力（Enterで前回の値を採用）
          (initget 6) ; 0および負の数を禁止
          (setq inp (getdist pick_pt (strcat "\n1つ目のオフセット距離 <" (rtos *COFF_LAST_DIST* 2 2) ">: ")))
          (if (null inp)
            (setq dist *COFF_LAST_DIST*)
            (setq dist inp
                  *COFF_LAST_DIST* inp)
          )

          ;; 1回目の方向指示（この1回だけクリック）
          (setq side (getpoint pick_pt "\nオフセットする方向をクリック: "))
          (if side
            (progn
              (setq side_wcs (trans side 1 0))

              ;; 1回目のオフセット（まずは正の方向で試行）
              (setq res (vl-catch-all-apply 'vlax-invoke (list vla_obj 'Offset dist)))

              (if (or (vl-catch-all-error-p res) (null res))
                ;; +dist で作図不可の場合は -dist で試行
                (progn
                  (setq res (vl-catch-all-apply 'vlax-invoke (list vla_obj 'Offset (- dist))))
                  (if (or (vl-catch-all-error-p res) (null res))
                    (princ "\n※オフセットに失敗しました（オフセット距離が大きすぎるか、自己交差しています）。")
                    (progn
                      (setq sign -1.0)
                      (setq cur_vla (if (listp res) (car res) res))
                    )
                  )
                )
                ;; +dist で作図成功した場合、クリック方向との一致を内積で判定
                (progn
                  (setq obj1 (if (listp res) (car res) res))
                  (setq p_old (vlax-curve-getClosestPointTo ent side_wcs))
                  (setq p_new (vlax-curve-getClosestPointTo (vlax-vla-object->ename obj1) side_wcs))

                  (setq vx_off (- (car p_new) (car p_old))
                        vy_off (- (cadr p_new) (cadr p_old))
                        vx_clk (- (car side_wcs) (car p_old))
                        vy_clk (- (cadr side_wcs) (cadr p_old)))

                  (setq dot (+ (* vx_off vx_clk) (* vy_off vy_clk)))

                  (if (>= dot 0.0)
                    ;; クリック方向と一致（正方向採用）
                    (progn
                      (setq sign 1.0)
                      (setq cur_vla obj1)
                    )
                    ;; クリック方向と反対（負方向採用） -> obj1 を削除して -dist で作り直し
                    (progn
                      (vla-Delete obj1)
                      (setq res (vl-catch-all-apply 'vlax-invoke (list vla_obj 'Offset (- dist))))
                      (if (or (vl-catch-all-error-p res) (null res))
                        (princ "\n※オフセットに失敗しました。")
                        (progn
                          (setq sign -1.0)
                          (setq cur_vla (if (listp res) (car res) res))
                        )
                      )
                    )
                  )
                )
              )

              ;; 1回目のオフセットが成功した場合、2回目以降の連続ループへ
              (if cur_vla
                (progn
                  (princ "\n--- 連続オフセット開始: Enterで同距離 / 数値入力で変更 / EscまたはEで終了 ---")
                  (setq continue_loop T)
                  (while continue_loop
                    (initget 6 "Exit _Exit")
                    (setq inp (getdist (strcat "\n次のオフセット距離 <" (rtos *COFF_LAST_DIST* 2 2) "> [終了(E)]: ")))

                    (cond
                      ;; 'E' または 'Exit' 入力時 -> 終了
                      ((eq inp "Exit")
                       (setq continue_loop nil)
                      )
                      ;; 距離入力またはEnter
                      (t
                       (if (null inp)
                         (setq dist *COFF_LAST_DIST*)
                         (setq dist inp
                               *COFF_LAST_DIST* inp)
                       )

                       ;; 決定した符号（sign）を掛けて同一方向へオフセット
                       (setq res (vl-catch-all-apply 'vlax-invoke (list cur_vla 'Offset (* sign dist))))
                       (if (or (vl-catch-all-error-p res) (null res))
                         (progn
                           (princ "\n※これ以上オフセットできません（形状が自己交差するかオフセット距離が大きすぎます）。")
                           (setq continue_loop nil)
                         )
                         (progn
                           (setq cur_vla (if (listp res) (car res) res))
                         )
                       )
                      )
                    )
                  )
                )
              )
            )
          )

          (vla-EndUndoMark undo_doc)
          (setq undo_doc nil)
        )
        (princ "\n※選択されたオブジェクトはオフセットに対応していません。")
      )
    )
  )

  (*error* nil)
  (princ "\nCOFF 終了。")
  (princ)
)

;;; --------------------------------------------------------------------------
;;; 2. MOFF (マルチ・オフセット) : 基準線からの累積距離
;;; --------------------------------------------------------------------------
(defun c:MOFF (/ ent dist side base_ent oldecho oldosmode undo_doc *error*)
  (vl-load-com)

  (defun *error* (msg)
    (while (> (getvar "CMDACTIVE") 0) (command))
    (if undo_doc (vla-EndUndoMark undo_doc))
    (if oldosmode (setvar "OSMODE" oldosmode))
    (if oldecho (setvar "CMDECHO" oldecho))
    (if (and msg (not (member msg '("Function cancelled" "quit / exit abort" "quit / exit による中断"))))
      (princ (strcat "\nエラー: " msg))
    )
    (princ)
  )

  (setq oldecho (getvar "CMDECHO"))
  (setq oldosmode (getvar "OSMODE"))
  (setvar "CMDECHO" 0)

  (setq ent (entsel "\n基準となる図形を選択: "))
  (if ent
    (progn
      (setq base_ent ent)
      (setq undo_doc (vla-get-ActiveDocument (vlax-get-acad-object)))
      (vla-StartUndoMark undo_doc)

      (while (progn (initget 6) (setq dist (getdist "\n基準からの合計距離 (終了はEscまたは空Enter): ")))
        (setq side (getpoint "\nオフセット方向をクリック: "))
        (if side
          (progn
            (setvar "OSMODE" 0)
            (command "._OFFSET" dist base_ent side "")
            (setvar "OSMODE" oldosmode)
          )
        )
      )

      (if oldosmode (setvar "OSMODE" oldosmode))
      (vla-EndUndoMark undo_doc)
      (setq undo_doc nil)
    )
  )

  (*error* nil)
  (princ "\nMOFF 終了。")
  (princ)
)

;;; --------------------------------------------------------------------------
;;; 3. ROFF (リピート・オフセット) : 一定距離で繰り返し
;;; --------------------------------------------------------------------------
(defun c:ROFF (/ ent dist side oldecho oldosmode undo_doc *error*)
  (vl-load-com)

  (defun *error* (msg)
    (while (> (getvar "CMDACTIVE") 0) (command))
    (if undo_doc (vla-EndUndoMark undo_doc))
    (if oldosmode (setvar "OSMODE" oldosmode))
    (if oldecho (setvar "CMDECHO" oldecho))
    (if (and msg (not (member msg '("Function cancelled" "quit / exit abort" "quit / exit による中断"))))
      (princ (strcat "\nエラー: " msg))
    )
    (princ)
  )

  (setq oldecho (getvar "CMDECHO"))
  (setq oldosmode (getvar "OSMODE"))
  (setvar "CMDECHO" 0)

  (initget 6)
  (if (setq dist (getdist "\n固定オフセット距離: "))
    (progn
      (setq undo_doc (vla-get-ActiveDocument (vlax-get-acad-object)))
      (vla-StartUndoMark undo_doc)

      (while (setq ent (entsel "\nオフセットする図形を選択 (終了はEsc): "))
        (setq side (getpoint "\nオフセット方向をクリック: "))
        (if side
          (progn
            (setvar "OSMODE" 0)
            (command "._OFFSET" dist ent side "")
            (setvar "OSMODE" oldosmode)
          )
        )
      )

      (if oldosmode (setvar "OSMODE" oldosmode))
      (vla-EndUndoMark undo_doc)
      (setq undo_doc nil)
    )
  )

  (*error* nil)
  (princ "\nROFF 終了。")
  (princ)
)

(princ "\n連続オフセットコマンドをロードしました: COFF, MOFF, ROFF")
(princ)
