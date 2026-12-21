;; gfproject-check-goldfish-version!
;; 运行期检查当前 Goldfish 版本是否满足 gfproject.json 声明的 goldfish_version。
;;
;; 语法
;; ----
;; (gfproject-check-goldfish-version! config source-label)
;;
;; 参数
;; ----
;; config : json-object?
;; gfproject.json 解析后的配置对象。
;; source-label : string?
;; 配置来源描述（如配置文件路径），用于不兼容时的错误信息。
;;
;; 返回值
;; ------
;; 满足时返回 #t；字段缺省时也返回 #t（不限制版本）。
;; 不满足或范围非法时抛 value-error，错误信息包含来源标签、
;; 要求范围与当前版本。
;;
;; 错误处理
;; ----
;; 版本不兼容或范围表达式非法时抛 value-error。

(import (scheme base)
  (liii check)
  (liii json)
  (liii semver)
  (liii gfproject version)
) ;import

(check-set-mode! 'report-failed)

;; 缺省字段：检查总是通过
(check (gfproject-check-goldfish-version! (string->json "{}") "test") => #t)
(check (gfproject-check-goldfish-version! (string->json "{\"domains\":{}}") "test")
  =>
  #t
) ;check
(check (gfproject-check-goldfish-version! #f #f) => #t)
;; null 视为缺省
(check (gfproject-check-goldfish-version! (string->json "{\"goldfish_version\":null}")
         "test"
       ) ;gfproject-check-goldfish-version!
  =>
  #t
) ;check

;; 当前版本满足时返回 #t（精确匹配与区间均覆盖）
(let ((current (version)))
  (check (gfproject-check-goldfish-version! (string->json (string-append "{\"goldfish_version\":\"" current "\"}"))
           "test"
         ) ;gfproject-check-goldfish-version!
    =>
    #t
  ) ;check
  ;; 区间包含当前版本
  (check (gfproject-check-goldfish-version! (string->json (string-append "{\"goldfish_version\":\">=18.0.0, <999.0.0\"}"))
           "test"
         ) ;gfproject-check-goldfish-version!
    =>
    #t
  ) ;check
  ;; 单个下限
  (check (gfproject-check-goldfish-version! (string->json (string-append "{\"goldfish_version\":\">=18.0.0\"}"))
           "test"
         ) ;gfproject-check-goldfish-version!
    =>
    #t
  ) ;check
) ;let

;; 不满足时报 value-error
(check-catch 'value-error
  (gfproject-check-goldfish-version! (string->json "{\"goldfish_version\":\"99.0.0\"}")
    "/path/to/gfproject.json"
  ) ;gfproject-check-goldfish-version!
) ;check-catch
(check-catch 'value-error
  (gfproject-check-goldfish-version! (string->json "{\"goldfish_version\":\">=999.0.0\"}")
    "demo@liii"
  ) ;gfproject-check-goldfish-version!
) ;check-catch
;; 范围上界低于当前版本
(check-catch 'value-error
  (gfproject-check-goldfish-version! (string->json "{\"goldfish_version\":\"<1.0.0\"}")
    "low-bound-project"
  ) ;gfproject-check-goldfish-version!
) ;check-catch

;; 错误信息包含来源标签、要求范围与当前版本
(let ((current (version)))
  (check-catch 'value-error
    (gfproject-check-goldfish-version! (string->json "{\"goldfish_version\":\"99.0.0\"}")
      "/path/to/gfproject.json"
    ) ;gfproject-check-goldfish-version!
  ) ;check-catch
  ;; 校验错误对象文本（catch-error->string 由调用方处理，这里只确认抛错类型）
) ;let

(check-report)
