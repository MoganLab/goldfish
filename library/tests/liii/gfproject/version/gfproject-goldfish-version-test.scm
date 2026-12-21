;; gfproject-goldfish-version
;; 读取 gfproject.json 顶层 goldfish_version 字段。
;;
;; 语法
;; ----
;; (gfproject-goldfish-version config)
;;
;; 参数
;; ----
;; config : json-object?
;; gfproject.json 解析后的配置对象。
;;
;; 返回值
;; ------
;; 字段字符串或 #f。字段缺失或为 null 时返回 #f；非字符串时报 type-error；
;; 字符串但格式非法（空串或不可解析的版本范围）时报 value-error。
;;
;; 错误处理
;; ----
;; 字段类型非法或范围表达式非法时抛错。

(import (scheme base)
  (liii check)
  (liii json)
  (liii semver)
  (liii gfproject version)
) ;import

(check-set-mode! 'report-failed)

;; 字段缺失或为 null 时返回 #f
(check (gfproject-goldfish-version (string->json "{}")) => #f)
(check (gfproject-goldfish-version (string->json "{\"domains\":{}}")) => #f)
(check (gfproject-goldfish-version #f) => #f)
;; null 视为缺省
(check (gfproject-goldfish-version (string->json "{\"goldfish_version\":null}"))
  =>
  #f
) ;check

;; 合法范围字符串原样返回（裸版本视为精确匹配）
(check (gfproject-goldfish-version (string->json "{\"goldfish_version\":\"18.11.83\"}")
       ) ;gfproject-goldfish-version
  =>
  "18.11.83"
) ;check
(check (gfproject-goldfish-version (string->json "{\"goldfish_version\":\"v18.11.83\"}")
       ) ;gfproject-goldfish-version
  =>
  "v18.11.83"
) ;check
;; 多条件区间
(check (gfproject-goldfish-version (string->json "{\"goldfish_version\":\">=18.11.0, <19.0.0\"}")
       ) ;gfproject-goldfish-version
  =>
  ">=18.11.0, <19.0.0"
) ;check
;; 单个比较运算符
(check (gfproject-goldfish-version (string->json "{\"goldfish_version\":\">=18.11.0\"}")
       ) ;gfproject-goldfish-version
  =>
  ">=18.11.0"
) ;check
;; 逗号两侧允许空白
(check (gfproject-goldfish-version (string->json "{\"goldfish_version\":\">= 18.11.0 , < 19.0.0\"}")
       ) ;gfproject-goldfish-version
  =>
  ">= 18.11.0 , < 19.0.0"
) ;check

;; 非字符串报 type-error
(check-catch 'type-error
  (gfproject-goldfish-version (string->json "{\"goldfish_version\":18}"))
) ;check-catch
(check-catch 'type-error
  (gfproject-goldfish-version (string->json "{\"goldfish_version\":true}"))
) ;check-catch
(check-catch 'type-error
  (gfproject-goldfish-version (string->json "{\"goldfish_version\":[\"18.11.83\"]}")
  ) ;gfproject-goldfish-version
) ;check-catch

;; 非法范围表达式报 value-error
(check-catch 'value-error
  (gfproject-goldfish-version (string->json "{\"goldfish_version\":\"\"}"))
) ;check-catch
(check-catch 'value-error
  (gfproject-goldfish-version (string->json "{\"goldfish_version\":\"  \"}"))
) ;check-catch
(check-catch 'value-error
  (gfproject-goldfish-version (string->json "{\"goldfish_version\":\"~1.0.0\"}"))
) ;check-catch
(check-catch 'value-error
  (gfproject-goldfish-version (string->json "{\"goldfish_version\":\">=abc\"}"))
) ;check-catch
(check-catch 'value-error
  (gfproject-goldfish-version (string->json "{\"goldfish_version\":\">=18.11.0,\"}")
  ) ;gfproject-goldfish-version
) ;check-catch
(check-catch 'value-error
  (gfproject-goldfish-version (string->json "{\"goldfish_version\":\"18.11.0.0\"}")
  ) ;gfproject-goldfish-version
) ;check-catch

(check-report)
