;; 中望CAD 2025 对齐+中心等间距排版插件

;; 全局命令定义
(defun c:DQZ () (align-objects "left"))    ; 左对齐
(defun c:DQY () (align-objects "right"))   ; 右对齐
(defun c:DQHZ () (align-objects "hcenter")); 横向居中
(defun c:DQS () (align-objects "top"))     ; 上端对齐
(defun c:DQX () (align-objects "bottom"))  ; 下端对齐
(defun c:DQCZ () (align-objects "vcenter")); 垂直居中
(defun c:DJJ () (distribute-objects-center)); 中心点等间距排版

;; ==================== 精准对齐函数（保持不变） ====================
(defun align-objects (align-mode / ss base-obj base-ext base-x base-y obj obj-ext dx dy i moved-count)
  (vl-load-com) ; 加载Visual LISP扩展
  
  ;; 步骤1：选择要对齐的对象
  (setq ss (ssget '((0 . "*")))) ; 选择所有类型的对象
  (if (not ss)
    (progn
      (princ "\n错误：未选择任何对象，命令取消。")
      (exit)
    )
  )
  
  ;; 步骤2：选择基准对象
  (setq base-obj (entsel "\n请选择对齐基准对象: "))
  (if (not base-obj)
    (progn
      (princ "\n错误：未选择基准对象，命令取消。")
      (exit)
    )
  )
  (setq base-obj (car base-obj))
  
  ;; 检查基准对象是否在选中集合中
  (if (not (ssmemb base-obj ss))
    (progn
      (princ "\n警告：基准对象不在选中集合中，将仅移动选中的对象。")
    )
  )
  
  ;; 获取基准对象的边界框
  (setq base-ext (vla-getboundingbox (vlax-ename->vla-object base-obj) 'minpt 'maxpt))
  (setq base-min (vlax-safearray->list minpt))
  (setq base-max (vlax-safearray->list maxpt))
  
  ;; 根据对齐模式计算基准坐标
  (cond
    ((= align-mode "left")
     (setq base-x (car base-min))
    )
    ((= align-mode "right")
     (setq base-x (car base-max))
    )
    ((= align-mode "hcenter")
     (setq base-x (/ (+ (car base-min) (car base-max)) 2.0))
    )
    ((= align-mode "top")
     (setq base-y (cadr base-max))
    )
    ((= align-mode "bottom")
     (setq base-y (cadr base-min))
    )
    ((= align-mode "vcenter")
     (setq base-y (/ (+ (cadr base-min) (cadr base-max)) 2.0))
    )
  )
  
  ;; 遍历所有选中对象进行对齐
  (setq i 0)
  (setq moved-count 0)
  (repeat (sslength ss)
    (setq obj (ssname ss i))
    (if (/= obj base-obj) ; 跳过基准对象本身
      (progn
        ;; 获取当前对象的边界框
        (setq obj-ext (vla-getboundingbox (vlax-ename->vla-object obj) 'obj-min 'obj-max))
        (setq obj-min (vlax-safearray->list obj-min))
        (setq obj-max (vlax-safearray->list obj-max))
        
        ;; 计算移动距离
        (cond
          ((or (= align-mode "left") (= align-mode "right") (= align-mode "hcenter"))
           (cond
             ((= align-mode "left")
              (setq dx (- base-x (car obj-min)))
             )
             ((= align-mode "right")
              (setq dx (- base-x (car obj-max)))
             )
             ((= align-mode "hcenter")
              (setq dx (- base-x (/ (+ (car obj-min) (car obj-max)) 2.0)))
             )
           )
           (setq dy 0)
          )
          ((or (= align-mode "top") (= align-mode "bottom") (= align-mode "vcenter"))
           (cond
             ((= align-mode "top")
              (setq dy (- base-y (cadr obj-max)))
             )
             ((= align-mode "bottom")
              (setq dy (- base-y (cadr obj-min)))
             )
             ((= align-mode "vcenter")
              (setq dy (- base-y (/ (+ (cadr obj-min) (cadr obj-max)) 2.0)))
             )
           )
           (setq dx 0)
          )
        )
        
        ;; 移动对象（只有当需要移动时才执行）
        (if (or (not (equal dx 0.0 1e-6)) (not (equal dy 0.0 1e-6)))
          (progn
            (vla-move (vlax-ename->vla-object obj)
                      (vlax-3d-point 0 0 0)
                      (vlax-3d-point dx dy 0)
            )
            (setq moved-count (1+ moved-count))
          )
        )
      )
    )
    (setq i (1+ i))
  )
  
  (princ (strcat "\n成功对齐 " (itoa moved-count) " 个对象。"))
  (princ)
)

;; ==================== 全新中心点等间距排版函数 ====================
(defun distribute-objects-center (/ ss boundary1 boundary2 b1-min b1-max b2-min b2-max 
                                    dir b1-center b2-center total-distance obj-list 
                                    i obj obj-min obj-max gap moved-count n target-center)
  (vl-load-com)
  
  ;; 步骤1：选择要等间距排版的对象
  (setq ss (ssget '((0 . "*"))))
  (if (not ss)
    (progn
      (princ "\n错误：未选择任何对象，命令取消。")
      (exit)
    )
  )
  (if (< (sslength ss) 3)
    (progn
      (princ "\n错误：至少需要选择3个对象（2个边界+1个待排版）才能进行等间距排版。")
      (exit)
    )
  )
  
  ;; 步骤2：选择第一个边界对象
  (setq boundary1 (entsel "\n请选择第一个边界对象: "))
  (if (not boundary1)
    (progn
      (princ "\n错误：未选择第一个边界对象，命令取消。")
      (exit)
    )
  )
  (setq boundary1 (car boundary1))
  
  ;; 步骤3：选择第二个边界对象
  (setq boundary2 (entsel "\n请选择第二个边界对象: "))
  (if (not boundary2)
    (progn
      (princ "\n错误：未选择第二个边界对象，命令取消。")
      (exit)
    )
  )
  (setq boundary2 (car boundary2))
  
  (if (= boundary1 boundary2)
    (progn
      (princ "\n错误：两个边界对象不能是同一个对象。")
      (exit)
    )
  )
  
  ;; 获取两个边界对象的边界框和中心点
  (vla-getboundingbox (vlax-ename->vla-object boundary1) 'b1-minpt 'b1-maxpt)
  (setq b1-min (vlax-safearray->list b1-minpt))
  (setq b1-max (vlax-safearray->list b1-maxpt))
  (setq b1-center-x (/ (+ (car b1-min) (car b1-max)) 2.0))
  (setq b1-center-y (/ (+ (cadr b1-min) (cadr b1-max)) 2.0))
  
  (vla-getboundingbox (vlax-ename->vla-object boundary2) 'b2-minpt 'b2-maxpt)
  (setq b2-min (vlax-safearray->list b2-minpt))
  (setq b2-max (vlax-safearray->list b2-maxpt))
  (setq b2-center-x (/ (+ (car b2-min) (car b2-max)) 2.0))
  (setq b2-center-y (/ (+ (cadr b2-min) (cadr b2-max)) 2.0))
  
  ;; 自动判断排版方向（横向/纵向）
  (setq dx-boundary (abs (- b1-center-x b2-center-x)))
  (setq dy-boundary (abs (- b1-center-y b2-center-y)))
  
  (if (> dx-boundary dy-boundary)
    (setq dir "horizontal") ; 横向排版
    (setq dir "vertical")   ; 纵向排版
  )
  
  ;; 收集所有要排版的对象（排除边界对象）并计算中心点
  (setq obj-list '())
  (setq i 0)
  (repeat (sslength ss)
    (setq obj (ssname ss i))
    (if (and (/= obj boundary1) (/= obj boundary2))
      (progn
        (vla-getboundingbox (vlax-ename->vla-object obj) 'obj-minpt 'obj-maxpt)
        (setq obj-min (vlax-safearray->list obj-minpt))
        (setq obj-max (vlax-safearray->list obj-maxpt))
        (setq obj-center-x (/ (+ (car obj-min) (car obj-max)) 2.0))
        (setq obj-center-y (/ (+ (cadr obj-min) (cadr obj-max)) 2.0))
        ;; 存储对象信息：(对象名 中心X 中心Y)
        (setq obj-list (append obj-list (list (list obj obj-center-x obj-center-y))))
      )
    )
    (setq i (1+ i))
  )
  
  ;; 检查非边界对象数量
  (cond
    ((= (length obj-list) 0)
     (progn
       (princ "\n错误：没有需要排版的对象（所有选中对象都是边界对象）。")
       (exit)
     )
    )
    ((= (length obj-list) 1)
     (progn
       (princ "\n提示：只有1个非边界对象，无需等间距排版。")
       (princ "\n将自动将该对象对齐到两个边界的中心位置。")
       ;; 单个对象居中处理
       (setq obj (car (car obj-list)))
       (setq obj-center-x (nth 1 (car obj-list)))
       (setq obj-center-y (nth 2 (car obj-list)))
       
       (if (= dir "horizontal")
         (progn
           (setq target-center (/ (+ b1-center-x b2-center-x) 2.0))
           (setq dx (- target-center obj-center-x))
           (setq dy 0)
         )
         (progn
           (setq target-center (/ (+ b1-center-y b2-center-y) 2.0))
           (setq dx 0)
           (setq dy (- target-center obj-center-y))
         )
       )
       
       (vla-move (vlax-ename->vla-object obj)
                 (vlax-3d-point 0 0 0)
                 (vlax-3d-point dx dy 0)
       )
       (princ "\n已将对象居中对齐到两个边界之间。")
       (exit)
     )
    )
  )
  
  ;; 对对象进行排序（保持原有相对顺序）
  (if (= dir "horizontal")
    ;; 横向：按中心X坐标从小到大排序
    (setq obj-list (vl-sort obj-list '(lambda (a b) (< (nth 1 a) (nth 1 b)))))
    ;; 纵向：按中心Y坐标从小到大排序
    (setq obj-list (vl-sort obj-list '(lambda (a b) (< (nth 2 a) (nth 2 b)))))
  )
  
  ;; 计算中心点之间的总距离和等间距
  (if (= dir "horizontal")
    (progn
      ;; 确保从左到右
      (if (> b1-center-x b2-center-x)
        (progn
          (setq temp b1-center-x)
          (setq b1-center-x b2-center-x)
          (setq b2-center-x temp)
        )
      )
      (setq total-distance (- b2-center-x b1-center-x))
      ;; 关键：中心点等间距 = 总距离 / (对象数量 + 1)
      (setq gap (/ total-distance (1+ (length obj-list))))
    )
    (progn
      ;; 确保从下到上
      (if (> b1-center-y b2-center-y)
        (progn
          (setq temp b1-center-y)
          (setq b1-center-y b2-center-y)
          (setq b2-center-y temp)
        )
      )
      (setq total-distance (- b2-center-y b1-center-y))
      ;; 关键：中心点等间距 = 总距离 / (对象数量 + 1)
      (setq gap (/ total-distance (1+ (length obj-list))))
    )
  )
  
  ;; 显示计算信息
  (princ (strcat "\n排版方向：" (if (= dir "horizontal") "横向" "纵向")))
  (princ (strcat "\n边界中心点总距离：" (rtos total-distance 2 3)))
  (princ (strcat "\n计算出的中心点等间距：" (rtos gap 2 3)))
  
  ;; 开始移动对象到目标中心点
  (setq moved-count 0)
  (setq n 1) ; 从第1个间隔开始
  
  (foreach obj-info obj-list
    (setq obj (car obj-info))
    (setq obj-center-x (nth 1 obj-info))
    (setq obj-center-y (nth 2 obj-info))
    
    (if (= dir "horizontal")
      (progn
        (setq target-center (+ b1-center-x (* n gap)))
        (setq dx (- target-center obj-center-x))
        (setq dy 0)
      )
      (progn
        (setq target-center (+ b1-center-y (* n gap)))
        (setq dx 0)
        (setq dy (- target-center obj-center-y))
      )
    )
    
    ;; 移动对象（只有当需要移动时才执行）
    (if (or (not (equal dx 0.0 1e-6)) (not (equal dy 0.0 1e-6)))
      (progn
        (vla-move (vlax-ename->vla-object obj)
                  (vlax-3d-point 0 0 0)
                  (vlax-3d-point dx dy 0)
        )
        (setq moved-count (1+ moved-count))
      )
    )
    
    (setq n (1+ n))
  )
  
  (princ (strcat "\n成功等间距排版 " (itoa moved-count) " 个对象。"))
  (princ)
)

;; 加载时自动提示
(princ "\n=====================================")
(princ "\n对齐+中心等间距排版插件")
(princ "\n已加载成功！可用命令：")
(princ "\n--- 对齐命令 ---")
(princ "\n  DQZ  - 左对齐（所有对象最左侧对齐基准）")
(princ "\n  DQY  - 右对齐（所有对象最右侧对齐基准）")
(princ "\n  DQHZ - 横向居中（所有对象水平中心对齐基准）")
(princ "\n  DQS  - 上端对齐（所有对象最上端对齐基准）")
(princ "\n  DQX  - 下端对齐（所有对象最下端对齐基准）")
(princ "\n  DQCZ - 垂直居中（所有对象垂直中心对齐基准）")
(princ "\n--- 排版命令 ---")
(princ "\n  DJJ  - 中心点等间距排版（图形专用）")
(princ "\n=====================================")
(princ)
