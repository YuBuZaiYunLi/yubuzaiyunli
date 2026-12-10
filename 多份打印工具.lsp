;;; ============================================================
;;;  多份打印工具.lsp   v3（含选择界面 + 彩色/黑白）
;;;  适用：AutoCAD 2007 及以上（中/英文版均可）
;;;
;;;  加载：APPLOAD 选本文件，或直接拖进绘图区
;;;  永久加载：APPLOAD -> 启动组(内容) -> 添加本文件
;;;
;;;  命令：
;;;    PP      弹出选择界面（推荐）：
;;;            打印方式 / 绘图仪 / 图纸尺寸 / 比例 / 方向 /
;;;            份数 / 彩色或黑白 / 输出到打印机或PDF / 目录
;;;    PRN     当前布局打 N 份（命令行，不用界面）
;;;    PRW     框选多图框逐个打（命令行）
;;;    PDFN    当前布局出 N 份 PDF
;;;    PDFALL  全部布局导出 PDF
;;;
;;;  彩色/黑白说明：
;;;    彩色 = acad.ctb（保留对象颜色，但图层颜色若本身是黑则仍为黑）
;;;    黑白 = monochrome.ctb（全部按黑色出图）
;;;    也可在列表里选本院自定义 CTB（如 市政.ctb）
;;;    “不使用”= 不套打印样式表，完全按图层颜色输出
;;; ============================================================

(vl-load-com)
(setvar "CMDECHO" 0)

;; ---------------- 通用工具 ----------------
(defun dp:fixdir (d)
  (if (and (> (strlen d) 0) (/= (substr d (strlen d) 1) "\\"))
    (setq d (strcat d "\\"))
  )
  d
)

(defun dp:activelayout ()
  (vla-get-ActiveLayout (vla-get-ActiveDocument (vlax-get-acad-object)))
)

(defun dp:prefs-files ()
  (vla-get-Files (vla-get-Preferences (vlax-get-acad-object)))
)

(defun dp:dir-of (propname / r)
  (setq r (vl-catch-all-apply 'vlax-get-property (list (dp:prefs-files) propname)))
  (if (vl-catch-all-error-p r) "" r)
)

(defun dp:noext (s / i)
  (setq i (strlen s))
  (while (and (> i 0) (/= (substr s i 1) "."))
    (setq i (1- i))
  )
  (if (> i 0) (substr s 1 (1- i)) s)
)

(defun dp:pad2 (i)
  (if (< i 10) (strcat "0" (itoa i)) (itoa i))
)

;; ---------------- 设备与样式表列表 ----------------
(defun dp:dev-list (/ d lst)
  (setq d (dp:dir-of "PrinterConfigPath"))
  (setq lst (if (> (strlen d) 0) (vl-directory-files d "*.pc3" 1) nil))
  (setq lst (mapcar 'dp:noext lst))
  (if (member "DWG To PDF" lst)
    (setq lst (cons "DWG To PDF.pc3" (vl-remove "DWG To PDF" lst)))
    (setq lst (cons "DWG To PDF.pc3" lst))
  )
  lst
)

(defun dp:ctb-list (/ d lst)
  (setq d (dp:dir-of "PrinterStyleSheetPath"))
  (setq lst (if (> (strlen d) 0) (vl-directory-files d "*.ctb" 1) nil))
  (setq lst (vl-remove "acad.ctb" (vl-remove "monochrome.ctb" lst)))
  (setq *dp:ctbl* (append (list "彩色（保留对象颜色）"
                                "黑白（全黑出图）"
                                "不使用打印样式表")
                          lst))
  (setq *dp:ctbv* (append (list "acad.ctb" "monochrome.ctb" ".") lst))
  *dp:ctbl*
)

;; ---------------- DCL：运行期生成临时文件 ----------------
(defun dp:dcl-lines ()
  (list
    "dp_plot : dialog { label = \"多份 / 批量打印\";"
    "  : boxed_radio_row { label = \"打印方式\";"
    "    : radio_button { label = \"当前布局，打 N 份\"; key = \"m1\"; }"
    "    : radio_button { label = \"框选多个图框，逐个打\"; key = \"m2\"; }"
    "    : radio_button { label = \"全部布局导出 PDF\"; key = \"m3\"; }"
    "  }"
    "  : popup_list { label = \"绘图仪 / PDF驱动\"; key = \"dev\"; edit_width = 40; }"
    "  : edit_box { label = \"或手输打印机名\"; key = \"dev2\"; edit_width = 40; }"
    "  : row {"
    "    : edit_box { label = \"图纸尺寸\"; key = \"pap\"; edit_width = 14; }"
    "    : edit_box { label = \"比例\"; key = \"sc\"; edit_width = 6; }"
    "    : popup_list { label = \"方向\"; key = \"ori\"; edit_width = 6; }"
    "  }"
    "  : row {"
    "    : edit_box { label = \"份数\"; key = \"num\"; edit_width = 4; }"
    "    : popup_list { label = \"颜色 / 样式\"; key = \"ctb\"; edit_width = 24; }"
    "  }"
    "  : row {"
    "    : popup_list { label = \"输出\"; key = \"outp\"; edit_width = 12; }"
    "    : edit_box { label = \"PDF 目录\"; key = \"dir\"; edit_width = 30; }"
    "  }"
    "  : text { label = \"尺寸须与驱动里的名称一致，如 A3 或 ISO A3 (420.00 x 297.00 MM)\"; }"
    "  spacer;"
    "  ok_cancel;"
    "}"
  )
)

(defun dp:write-lines (path lines / f)
  (setq f (open path "w"))
  (foreach l lines (write-line l f))
  (close f)
  path
)

(defun dp:load-dcl (/ p id)
  (setq p (vl-filename-mktemp "dpplot" nil ".dcl"))
  (dp:write-lines p (dp:dcl-lines))
  (setq id (load_dialog p))
  (if (< id 0) (progn (vl-file-delete p) nil) id)
)

;; ---------------- 对话框回调 ----------------
(defun dp:pick (k)
  (setq *dp:mode* k)
  (set_tile "m1" (if (= k "m1") "1" "0"))
  (set_tile "m2" (if (= k "m2") "1" "0"))
  (set_tile "m3" (if (= k "m3") "1" "0"))
)

(defun dp:accept ()
  (setq *dp:res* (list *dp:mode*
                       (get_tile "dev") (get_tile "dev2")
                       (get_tile "pap") (get_tile "sc") (get_tile "num")
                       (get_tile "ctb") (get_tile "ori")
                       (get_tile "outp") (get_tile "dir")))
  (done_dialog 1)
)

(defun dp:fill (key lst sel / i)
  (start_list key)
  (foreach x lst (add_list x))
  (end_list)
  (if sel (set_tile key (itoa sel)))
)

;; ---------------- 打印核心（-PLOT 序列） ----------------
;; outfile 为 nil 时送打印机；非 nil 时写文件
(defun dp:seq-make (dev pap ori sc ctb p1 p2 outfile / s)
  (setq s (list "Y" "" dev pap "M" ori "N"))
  (if p1
    (setq s (append s (list "W" p1 p2)))
    (setq s (append s (list "")))
  )
  (setq s (append s (list sc "0.00,0.00" "Y" ctb "Y" "N" "N" "N")))
  (if outfile
    (setq s (append s (list "Y" outfile "N" "Y")))
    (setq s (append s (list "N" "N" "Y")))
  )
  s
)

(defun dp:do-plot (dev pap ori sc ctb p1 p2 outfile)
  (apply 'vl-cmdf (append (list "_.-plot")
                          (dp:seq-make dev pap ori sc ctb p1 p2 outfile)))
  (princ)
)

;; 当前布局打 N 份
(defun dp:print-layout (n dev pap ori sc ctb / i)
  (setq i 1)
  (while (<= i n)
    (princ (strcat "\n>>> 第 " (itoa i) " / " (itoa n) " 份"))
    (dp:do-plot dev pap ori sc ctb nil nil nil)
    (setq i (1+ i))
  )
  (princ (strcat "\n完成：当前布局共 " (itoa n) " 份。"))
)

;; 当前布局出 N 份 PDF
(defun dp:pdf-layout (n dev pap sc ctb dir / i nm f)
  (setq nm (vla-get-Name (dp:activelayout)))
  (setq i 1)
  (while (<= i n)
    (setq f (strcat dir nm "_" (itoa i) ".pdf"))
    (princ (strcat "\n>>> 输出 " f))
    (dp:do-plot dev pap "L" sc ctb nil nil f)
    (setq i (1+ i))
  )
  (princ (strcat "\n完成：已输出 " (itoa n) " 份 PDF 到 " dir))
)

;; 框选多图框逐个打
(defun dp:print-frames (n dev pap sc ctb topdf dir / ss cnt i e mn mx p1 p2 lst box w h ori k f ok)
  (princ "\n请框选要打印的图框（闭合多段线或图块，可一次多选）:")
  (if (setq ss (ssget '((0 . "LWPOLYLINE,POLYLINE,INSERT"))))
    (progn
      (setq cnt (sslength ss) i 0 lst nil)
      (repeat cnt
        (setq e (ssname ss i))
        (vla-getboundingbox (vlax-ename->vla-object e) 'mn 'mx)
        (setq p1 (vlax-safearray->list mn)
              p2 (vlax-safearray->list mx))
        (setq lst (cons (list p1 p2) lst))
        (setq i (1+ i))
      )
      ;; 自上而下、同一行自左而右
      (setq lst (vl-sort lst
                  '(lambda (a b)
                     (if (equal (cadr (car a)) (cadr (car b)) 5.0)
                       (< (car (car a)) (car (car b)))
                       (> (cadr (car a)) (cadr (car b)))
                     )
                   )
                )
      )
      (setq i 1 ok 0)
      (foreach box lst
        (setq p1 (trans (car box) 0 1)
              p2 (trans (cadr box) 0 1))
        (setq w (abs (- (car p2) (car p1))))
        (setq h (abs (- (cadr p2) (cadr p1))))
        (setq ori (if (> w h) "L" "P"))
        (setq k 1)
        (while (<= k n)
          (if topdf
            (setq f (strcat dir "图框" (dp:pad2 i) "_" (itoa k) ".pdf"))
            (setq f nil)
          )
          (princ (strcat "\n>>> 图框 " (itoa i) " / 第 " (itoa k) " 份"
                         (if f (strcat "  -> " f) "")))
          (dp:do-plot dev pap ori sc ctb p1 p2 f)
          (setq k (1+ k))
        )
        (setq ok (1+ ok) i (1+ i))
      )
      (princ (strcat "\n完成：共处理 " (itoa ok) " 个图框，每个 " (itoa n) " 份。"))
    )
    (princ "\n未选中对象，已取消。")
  )
)

;; 全部布局导出 PDF
(defun dp:pdf-all (dir / coll cnt i lay nm ok)
  (setq coll (vla-get-Layouts (vla-get-ActiveDocument (vlax-get-acad-object))))
  (setq cnt (vla-get-Count coll) i 0 ok 0)
  (while (< i cnt)
    (setq lay (vla-item coll i))
    (setq nm (vla-get-Name lay))
    (if (not (member nm '("Model" "模型")))
      (progn
        (if (not (vl-catch-all-error-p
                  (vl-catch-all-apply 'vla-PlotToFile
                    (list lay (strcat dir nm ".pdf")))))
          (setq ok (1+ ok))
          (princ (strcat "\n  跳过（页面设置不可输出文件）: " nm))
        )
      )
    )
    (setq i (1+ i))
  )
  (princ (strcat "\n完成：成功导出 " (itoa ok) " 个布局的 PDF 到 " dir))
)

;; ---------------- 主命令：弹界面 ----------------
(defun c:PP (/ id r mode dev dev2 pap sc nstr ctbidx oriidx outidx dir
             n ctb ori topdf)
  (setq *dp:mode* "m1")
  (if (not (setq id (dp:load-dcl)))
    (princ "\n对话框加载失败，请改用 PRN / PRW / PDFALL 命令行方式。")
    (progn
      (new_dialog "dp_plot" id)
      (dp:fill "dev" (dp:dev-list) 0)
      (dp:fill "ctb" (dp:ctb-list) 1)
      (dp:fill "ori" (list "横向(L)" "纵向(P)") 0)
      (dp:fill "outp" (list "打印机" "PDF文件") 0)
      (set_tile "pap" "A3")
      (set_tile "sc" "1:1")
      (set_tile "num" "1")
      (set_tile "dir" (getvar "DWGPREFIX"))
      (set_tile "dev2" "")
      (set_tile "m1" "1")
      (action_tile "m1" "(dp:pick \"m1\")")
      (action_tile "m2" "(dp:pick \"m2\")")
      (action_tile "m3" "(dp:pick \"m3\")")
      (action_tile "accept" "(dp:accept)")
      (setq r (start_dialog))
      (unload_dialog id)
      (if (= r 1)
        (progn
          (setq mode (nth 0 *dp:res*)
                dev (nth 1 *dp:res*)
                dev2 (nth 2 *dp:res*)
                pap (nth 3 *dp:res*)
                sc (nth 4 *dp:res*)
                nstr (nth 5 *dp:res*)
                ctbidx (nth 6 *dp:res*)
                oriidx (nth 7 *dp:res*)
                outidx (nth 8 *dp:res*)
                dir (nth 9 *dp:res*))
          (if (> (strlen dev2) 0) (setq dev dev2))
          (if (= pap "") (setq pap "A3"))
          (if (= sc "") (setq sc "1:1"))
          (setq n (atoi nstr))
          (if (< n 1) (setq n 1))
          (setq ctb (nth (atoi ctbidx) *dp:ctbv*))
          (setq ori (if (= (atoi oriidx) 1) "P" "L"))
          (setq topdf (or (= mode "m3") (= (atoi outidx) 1)))
          (setq dir (dp:fixdir (if (= dir "") (getvar "DWGPREFIX") dir)))
          ;; 输出 PDF 时，设备必须是能写文件的驱动
          (if (and topdf (not (vl-string-search "PDF" dev)))
            (setq dev "DWG To PDF.pc3")
          )
          (cond
            ((= mode "m3") (dp:pdf-all dir))
            ((= mode "m1") (if topdf
                             (dp:pdf-layout n dev pap sc ctb dir)
                             (dp:print-layout n dev pap ori sc ctb)))
            ((= mode "m2") (dp:print-frames n dev pap sc ctb topdf dir))
          )
        )
      )
    )
  )
  (setvar "CMDECHO" 1)
  (princ)
)

;; ---------------- 命令行版（不弹界面） ----------------
(defun c:PRN (/ n dev pap ori ctb i)
  (setq n (getint "\n打印份数 <1>: "))
  (if (null n) (setq n 1))
  (setq dev (getstring t "\n打印机/绘图仪名称: "))
  (setq pap (getstring t "\n图纸尺寸（如 A3）: "))
  (setq ori (getstring t "\n方向 [横向 L / 纵向 P] <L>: "))
  (if (or (null ori) (= ori "")) (setq ori "L"))
  (setq ctb (getstring t "\n打印样式表（彩色 acad.ctb / 黑白 monochrome.ctb）: "))
  (if (null ctb) (setq ctb "monochrome.ctb"))
  (dp:print-layout n dev pap ori "1:1" ctb)
  (setvar "CMDECHO" 1)
  (princ)
)

(defun c:PRW (/ n dev pap sc ctb dir)
  (setq n (getint "\n每张份数 <1>: "))
  (if (null n) (setq n 1))
  (setq dev (getstring t "\n打印机/绘图仪名称: "))
  (setq pap (getstring t "\n图纸尺寸（如 A3）: "))
  (setq sc (getstring t "\n比例 <1:1>: "))
  (if (= sc "") (setq sc "1:1"))
  (setq ctb (getstring t "\n打印样式表 <monochrome.ctb>: "))
  (if (= ctb "") (setq ctb "monochrome.ctb"))
  (setq dir (dp:fixdir (getvar "DWGPREFIX")))
  (dp:print-frames n dev pap sc ctb nil dir)
  (setvar "CMDECHO" 1)
  (princ)
)

(defun c:PDFN (/ n dir lay nm i f)
  (setq n (getint "\n输出份数 <1>: "))
  (if (null n) (setq n 1))
  (setq dir (getstring t (strcat "\n输出目录（回车=" (getvar "DWGPREFIX") "）: ")))
  (if (= dir "") (setq dir (getvar "DWGPREFIX")))
  (setq dir (dp:fixdir dir))
  (setq lay (dp:activelayout))
  (setq nm (vla-get-Name lay))
  (setq i 1)
  (while (<= i n)
    (setq f (strcat dir nm "_" (itoa i) ".pdf"))
    (if (vl-catch-all-error-p (vl-catch-all-apply 'vla-PlotToFile (list lay f)))
      (princ (strcat "\n失败：布局《" nm "》页面设置里须是 DWG To PDF.pc3"))
      (princ (strcat "\n已输出 " f))
    )
    (setq i (1+ i))
  )
  (princ)
)

(defun c:PDFALL (/ dir)
  (setq dir (getstring t (strcat "\n输出目录（回车=" (getvar "DWGPREFIX") "）: ")))
  (if (= dir "") (setq dir (getvar "DWGPREFIX")))
  (dp:pdf-all (dp:fixdir dir))
  (princ)
)

(princ "\n;; 已加载： PP 界面打印 | PRN 打N份 | PRW 多图框 | PDFN N份PDF | PDFALL 全部布局")
(princ)
