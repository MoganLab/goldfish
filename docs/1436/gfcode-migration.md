# gfcode 迁移说明（issue 1436 / step 4）

> 因工作区权限限制，gfcode 的实际修改未在本次会话中执行。
> 以下为精确到调用点的迁移方案，可机械执行。
> goldfish 侧新 API（`spawn-task` / `spawn-task/source` / `task-result-*`）已实现并通过测试，
> 旧接口目前仍是兼容包装，gfcode 迁移可分批进行，无顺序依赖。

## 1. `go-apply/source` → `spawn-task/source`（4 处，纯重命名）

签名、语义、错误信封完全一致，直接改名：

- `app/gfcode/app/interactive/worker-spawn.scm:56`
- `app/gfcode/app/interactive/worker-spawn.scm:80`
- `app/gfcode/app/interactive/completion-jobs.scm:24`
- `app/tests/gfcode/app/interactive/worker-spawn/pi-worker-spawn-poll-errors-bang-test.scm:65`

```diff
-(go-apply/source (procedure-source fn) (rootlet) args result-ch)
+(spawn-task/source (procedure-source fn) (rootlet) args result-ch)
```

## 2. `go-result` → `spawn-task/source`（2 处，同一文件）

`code/tests/liii/pi/code/config/config-worker-registry-test.scm:49,62`

旧：

```scheme
(let* ((ch (go-result ()
             (extension-registry-default-tool-names (default-extension-registry))))
       (res (chan-recv! ch 10000)))
  (check (car res) => 'ok)
  (check (member "web_search" (cadr res)) => '("web_search")))
```

新：

```scheme
(let* ((ch (make-chan 1)))
  (spawn-task/source
    '(lambda () (extension-registry-default-tool-names (default-extension-registry)))
    (rootlet) '() ch)
  (let ((res (chan-recv! ch 10000)))
    (check (task-result-ok? res) => #t)
    (check (member "web_search" (task-result-value res)) => '("web_search"))))
```

第二处同理，body 为 `(let* ((parsed ...) (cfg ...)) (pi-cfg-ref cfg 'tools))`，
改为 `(spawn-task/source '(lambda () (let* ...)) (rootlet) '() ch)`。

注意：`go-result` 的 body 在主会话词法环境中求值自由变量，而显式
`'(lambda () ...)` 只引用 rootlet 可见绑定。这两处测试 body 只调用已导入的库函数，
迁移后行为一致。

## 3. `go-call` → `go` 宏（6 处）

### 3.1 命名函数（3 处）

- `plan/tests/gfcode/plan-mode/preview-execute-test.scm:104`
- `code/tests/e2e/questionnaire-e2e-test.scm:116`
- `code/tests/e2e/questionnaire-cancel-e2e-test.scm:106`

```diff
-(go-call run-plan-session events answers finished)
+(go (run-plan-session events answers finished))
```

```diff
-(go-call run-fake events answers finished)
+(go (run-fake events answers finished))
```

`go` 宏展开为 `go-call`，语义完全相同。

### 3.2 匿名 lambda（4 处）

- `code/tests/liii/pi/code/core/tools/bash/pi-execute-bash-test.scm:339,356`
- `app/tests/gfcode/app/interactive/bash/pi-bash-run-command-test.scm:58`
- `app/tests/gfcode/app/interactive/bash/%bash-run-abortable-test.scm:41`

旧：

```scheme
(go-call (lambda (ch) (sleep 0.5) (chan-send! ch 'abort 0)) sig)
```

新（定义命名函数后用 `go`，或保留 `go-call` 直接展开形式）：

```scheme
(define (delay-abort ch)
  (sleep 0.5)
  (chan-send! ch 'abort 0))
...
(go (delay-abort sig))
```

> 若希望零行为差异，可保留 `(go-call (lambda ...) sig)`——`go-call` 仍受支持。
> 推荐命名函数形式，因为它不依赖匿名 lambda 的源码提取路径。

## 4. 可选清理：裸 list 拆包 → 访问器

以下位置在迁移后可顺手改为访问器，便于未来信封换 record：

- `worker-spawn.scm:92-95`：`(cadr result)` / `(caddr result)` → `task-result-error-tag` / `task-result-error-args`
- `worker-spawn.scm:122`：`(and (pair? result) (eq? (car result) 'error))` → `(task-result-error? result)`
- `completion-jobs.scm:33`：`(and (pair? r) (eq? (car r) 'ok))` → `(task-result-ok? r)`，`(cadr r)` → `(task-result-value r)`
- `worker-spawn.scm:57`：前导失败探测中的 `(eq? (car result) 'error)` → `(task-result-error? result)`

## 5. 迁移后验证

```bash
# goldfish 侧（本仓库）
bin/gf test goldfish/tests/liii/go/

# gfcode 侧
cd ~/git/gfcode
bin/gf test app/tests/gfcode/app/interactive/worker-spawn/
bin/gf test app/tests/gfcode/app/interactive/completion-jobs/
bin/gf test code/tests/liii/pi/code/config/config-worker-registry-test.scm
bin/gf test plan/tests/gfcode/plan-mode/preview-execute-test.scm
bin/gf test code/tests/e2e/questionnaire
bin/gf test code/tests/liii/pi/code/core/tools/bash/pi-execute-bash-test.scm
bin/gf test app/tests/gfcode/app/interactive/bash/
```

全部通过后，回到 goldfish 执行 step 5：删除 `go-call` / `go-apply` / `go-apply/source`
/ `go-result` / `go-result-recv!` 旧接口。
