;;; ==========================================================================
;;; テキスト角度合わせプログラム (TURN.lsp)
;;; コマンド名: TURN
;;; 概要: 選択した文字（TEXT / MTEXT）の角度を、指示した線の角度に合わせます。
;;;       文字が逆さまにならないよう自動で天地を補正します。
;;; ==========================================================================

(defun c:TURN (/ doc ss-text line-sel line-ent click-pt param deriv ang deg
                 i ent obj count ok-cnt skip-cnt rot-res undo_started *error*)
  (vl-load-com)

  ;; ================================
  ;; エラーハンドラ（安全復元）
  ;; ================================
  (defun *error* (msg)
    (if (and undo_started doc)
      (progn
        (vla-EndUndoMark doc)
        (setq undo_started nil)
      )
    )
    (if (and msg (not (member msg '("Function cancelled" "quit / exit abort" "quit / exit による中止"))))
      (princ (strcat "\nエラー: " msg))
    )
    (princ)
  )

  (setq doc (vla-get-ActiveDocument (vlax-get-acad-object)))

  ;; 1. 回転させたいテキストの選択（単一・複数どちらでも可）
  (princ "\n角度を変更する文字（TEXT / MTEXT）を選択してください: ")
  (setq ss-text (ssget '((0 . "TEXT,MTEXT"))))

  (if (null ss-text)
    (progn
      (princ "\n文字が選択されませんでした。")
      (exit)
    )
  )

  ;; 2. 角度の基準とする線の選択
  (setq line-sel nil)
  (while (and (null line-sel)
              (setq line-sel (entsel "\n角度の基準となる線（線分またはポリライン）をクリック: ")))
    (setq line-ent (car line-sel))
    (setq click-pt (cadr line-sel))
    
    ;; カーブ系オブジェクト（LINE, LWPOLYLINE, POLYLINE等）か判定
    (if (vl-catch-all-error-p (vl-catch-all-apply 'vlax-curve-getEndParam (list line-ent)))
      (progn
        (princ "\n線分またはポリラインを選択してください。")
        (setq line-sel nil)
      )
    )
  )

  (if (null line-sel)
    (progn
      (princ "\n線が選択されなかったため、処理を中断しました。")
      (exit)
    )
  )

  ;; 3. クリック位置における線の接線角度を計算（UCS->WCS変換対応）
  (setq click-pt (trans click-pt 1 0))
  (setq click-pt (vlax-curve-getClosestPointTo line-ent click-pt))
  (setq param (vlax-curve-getParamAtPoint line-ent click-pt))
  (setq deriv (vlax-curve-getFirstDeriv line-ent param))
  (setq ang (atan (cadr deriv) (car deriv))) ; -pi ? +pi

  ;; 角度を 0 ? 2pi に正規化
  (while (< ang 0.0)
    (setq ang (+ ang (* 2.0 pi)))
  )
  (while (>= ang (* 2.0 pi))
    (setq ang (- ang (* 2.0 pi))))

  ;; 4. 天地逆立ち防止補正（文字が読める向きに自動反転）
  ;; 角度が 90度超 ? 270度未満（左向き）の場合は 180度回転
  (if (and (> ang (* 0.5 pi)) (< ang (* 1.5 pi)))
    (setq ang (+ ang pi))
  )
  (while (>= ang (* 2.0 pi))
    (setq ang (- ang (* 2.0 pi))))

  (setq deg (/ (* ang 180.0) pi))

  ;; 5. テキストの角度を一括更新（ActiveX UNDOグループ化＋ロック画層保護）
  (vla-StartUndoMark doc)
  (setq undo_started T)

  (setq count (sslength ss-text))
  (setq i 0 ok-cnt 0 skip-cnt 0)
  (while (< i count)
    (setq ent (ssname ss-text i))
    (setq obj (vlax-ename->vla-object ent))
    (setq rot-res (vl-catch-all-apply 'vla-put-Rotation (list obj ang)))
    (if (vl-catch-all-error-p rot-res)
      (setq skip-cnt (1+ skip-cnt))
      (setq ok-cnt (1+ ok-cnt))
    )
    (setq i (1+ i))
  )

  (vla-EndUndoMark doc)
  (setq undo_started nil)

  (*error* nil)
  (princ (strcat "\n" (itoa ok-cnt) " 個の文字の角度を " (rtos deg 2 1) " 度に合わせました。"))
  (if (> skip-cnt 0)
    (princ (strcat "\n注意: ロック画層等により " (itoa skip-cnt) " 個の文字はスキップしました。"))
  )
  (princ)
)

(princ "\nテキスト角度合わせコマンド 'TURN' がロードされました。(コマンド: TURN)")
(princ)