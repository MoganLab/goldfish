;;
;; Copyright (C) 2026 The Goldfish Scheme Authors
;;
;; Licensed under the Apache License, Version 2.0 (the "License");
;; you may not use this file except in compliance with the License.
;; You may obtain a copy of the License at
;;
;; http://www.apache.org/licenses/LICENSE-2.0
;;
;; Unless required by applicable law or agreed to in writing, software
;; distributed under the License is distributed on an "AS IS" BASIS,
;; WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
;; See the License for the specific language governing permissions and
;; limitations under the License.
;;
;; gfproject.json 顶层 goldfish-version 字段的读取与运行期检查。
;; 字段可选，缺省时不限制；非空时必须是合法的版本范围表达式
;; （由 (liii semver) 的 semver-range-valid? 解释）。检查只覆盖
;; 单一配置文件自身的声明，不继承内置层或用户层的版本限制。

(define-library (liii gfproject version)
  (import (scheme base)
    (scheme write)
    (liii error)
    (liii json)
    (liii path)
    (liii semver)
    (liii string)
    (liii gfproject config)
    (liii gfproject external)
  ) ;import
  (export gfproject-goldfish-version gfproject-check-goldfish-version!
    gfproject-check-local-project! gfproject-check-tool-project!
  ) ;export
  (begin

    ;; 从配置对象中读取 goldfish-version 字段字符串。
    ;; 字段缺失或为 null 时返回 #f；非字符串时报 type-error，
    ;; 字符串但格式非法（如空串或不可解析的范围）时报 value-error。
    (define (gfproject-goldfish-version config)
      (if (or (not config) (json-null? config) (not (json-object? config)))
        #f
        (if (not (json-contains-key? config "goldfish-version"))
          #f
          (let ((v (json-ref config "goldfish-version")))
            (cond ((json-null? v) #f)
                  ((string? v)
                   (if (semver-range-valid? v)
                     v
                     (value-error "goldfish-version must be a valid version range, e.g. \">=18.11.0, <19.0.0\""
                       v
                     ) ;value-error
                   ) ;if
                  ) ;
                  (else (type-error "goldfish-version must be a string" v))
            ) ;cond
          ) ;let
        ) ;if
      ) ;if
    ) ;define

    ;; 检查当前 Goldfish 版本 (version) 是否满足 config 声明的 goldfish-version。
    ;; 字段缺省时返回 #t；满足返回 #t；不满足或范围非法时抛 value-error，
    ;; 错误信息包含 source-label（配置文件路径或描述）以便定位。
    (define (gfproject-check-goldfish-version! config source-label)
      (let ((range (gfproject-goldfish-version config)))
        (if (not range)
          #t
          (let ((current (version)))
            (if (semver-satisfies? current range)
              #t
              (value-error (string-append (if source-label source-label "gfproject.json")
                             " requires Goldfish version "
                             range
                             ", but current version is "
                             current
                           ) ;string-append
              ) ;value-error
            ) ;if
          ) ;let
        ) ;if
      ) ;let
    ) ;define

    ;; 检查当前项目本地 gfproject.json 的 goldfish-version。
    ;; 用于运行项目命令前的门禁；缺省项目或字段缺失时返回 #t。
    (define (gfproject-check-local-project!)
      (let ((local-path (gfproject-find-local-path)))
        (if (not local-path)
          #t
          (gfproject-check-goldfish-version! (gfproject-read-file local-path) local-path)
        ) ;if
      ) ;let
    ) ;define

    ;; 检查 tool-root 所属外部/已安装项目 gfproject.json 的 goldfish-version。
    ;; tool-root 无法定位到项目根时（如内置工具目录）返回 #t，不报错。
    ;; 用户级注册表 ~/.gf/gfproject.json 不是项目声明，其 goldfish-version
    ;; 不作为工具门禁；当向上定位到的项目根就是用户配置目录时跳过检查。
    (define (gfproject-check-tool-project! tool-root)
      (let ((ext-root (gfproject-find-project-root tool-root)))
        (if (not ext-root)
          #t
          (let ((user-path (gfproject-find-user-path)))
            (if
              (and user-path
                (string=? ext-root (path->string (path-parent (path user-path))))
              ) ;and
              #t
              (let ((cfg-path (path-join ext-root "gfproject.json")))
                (gfproject-check-goldfish-version! (gfproject-read-file cfg-path)
                  (path->string cfg-path)
                ) ;gfproject-check-goldfish-version!
              ) ;let
            ) ;if
          ) ;let
        ) ;if
      ) ;let
    ) ;define

  ) ;begin
) ;define-library
