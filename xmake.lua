set_version ("18.11.92")

-- mode
set_allowedmodes("releasedbg", "release", "debug", "profile")
add_rules("mode.releasedbg", "mode.release", "mode.debug", "mode.profile")

-- plat
set_allowedplats("linux", "macosx", "windows", "wasm")

-- proj
set_project("Goldfish Scheme")

-- repo
add_repositories("goldfish-repo xmake")

option("lto")
    set_description("Enable link-time optimization (LTO)")
    set_default(false)
    set_values(false, true)
option_end()

option("reproducible")
    set_description("Enable reproducible build (default on for Windows)")
    set_default(true)
    set_values(false, true)
option_end()

option("tbox")
    set_description("Use tbox installed via apt")
    set_default(false)
    set_values(false, true)
option_end()


local is_alpine = os.host() == "linux" and os.isfile("/etc/alpine-release")

option("system-deps")
    set_description("Use system dependences")
    set_default(is_alpine)
    set_values(false, true)
option_end()
local system = has_config("system-deps")

-- Debian 13 (trixie) 默认动态链接系统 libcurl / OpenSSL：由系统包管理器提供运行时
-- 库并负责安全更新，避免把整套静态 curl/ssl 编进二进制，显著减小 gf 与 .deb 体积。
-- 通过 option("system-curl") 默认开启、可用 --system-curl=n 关闭以做体积对比。
option("system-curl")
    set_description("Link against the system libcurl/OpenSSL on Debian 13 and Alpine (default on)")
    set_default(true)
    set_values(false, true)
option_end()
local function is_debian13_native()
    if is_cross() or not is_plat("linux") then
        return false
    end
    local name = (linuxos and linuxos.name and linuxos.name()) or "unknown"
    local ver = (linuxos and linuxos.version and linuxos.version()) or nil
    return name == "debian" and ver ~= nil and ver:major() == 13
end
local system_curl = (is_debian13_native() or (is_alpine and system)) and has_config("system-curl")
if system_curl then
    add_requires("pkgconfig::libcurl", {alias = "system_libcurl"})
    add_requires("pkgconfig::openssl", {alias = "system_openssl"})
end

option("pin-deps")
    set_description("Pin dependences version")
    set_default(true)
    set_values(false, true)
option_end()

option("http")
    set_description("Enable http")
    set_default(true)
    set_values(false, true)
option_end()

if has_config("http") and not is_plat("wasm") then
    if system_curl then
        -- Debian 13 默认路径：cpr 直接使用系统 libcurl，OpenSSL 由系统 libcurl
        -- 依赖同一套动态 libssl/libcrypto（pkgconfig::openssl 也一并链接给最终二进制，
        -- 满足 CPR 自身在 OPENSSL_BACKEND_USED 下直接引用的 OpenSSL 符号），绝不静态混链。
        add_requires("cpr", {system = false, configs = {ssl = true, ["system-curl"] = true}})
    else
        -- libcurl：统一用仓库内 3rdparty/curl-8.21.0 源码构建（xmake/packages/l/libcurl）。
        -- 不能用系统 libcurl：cpr(ssl=true) 会同时链入 xmake 的静态 openssl，与系统
        -- libcurl 依赖的动态 OpenSSL 混链时 ABI 不匹配，HTTPS 直接段错误（mogan devel/2092.md）
        add_requires("libcurl", {system = false})
        -- openssl3 默认会被 xmake 解析为系统包（macOS 上 pkg-config 命中 brew 的
        -- openssl，Linux 上命中发行版的 libssl），gf 因此动态链接系统 libssl/libcrypto，
        -- 系统 openssl 升级/卸载后（如 brew openssl@4 dylib 消失）直接启动崩溃。
        -- 全平台强制源码静态构建，不依赖系统 openssl（同 mogan xmake/requires.lua）。
        add_requireconfs("libcurl.openssl3", {system = false, override = true})
        add_requireconfs("cpr.libcurl.openssl3", {system = false, override = true})
        -- cpr 默认 ssl=false，会导致 libcurl 完全无法发起 HTTPS 请求，必须显式开启 ssl
        add_requires("cpr", {system = false, configs = {ssl = true}})
    end
end

-- Built-in S7 engine: compiled directly from source files in src/ (no external package dependency)

local TBOX_VERSION = "1.8.0"
if system then
    add_requires("pkgconfig::libtbox", {alias="tbox"})
elseif has_config("tbox") then
    add_requires("apt::libtbox-dev", {alias="tbox"})
else
    tbox_configs = {hash=true, ["force-utf8"]=true}
    if has_config("pin-deps") then
        add_requires("tbox " .. TBOX_VERSION, {system=system, configs=tbox_configs})
    else
        add_requires("tbox", {system=system, configs=tbox_configs})
    end
end

if is_plat("wasm") then
if has_config("pin-deps") then
    add_requires("emscripten 3.1.56")
else
    add_requires("emscripten")
end
    set_toolchains("emcc@emscripten")
end


-- local header only dependency, no need to (un)pin version
add_requires("argh v1.3.2")

-- zlib：(liii zlib) 压缩库的底层依赖（goldfish issue #1788）。
-- 版本与 mogan 一致：mogan 未显式 pin zlib，由 libpng/libssh2 等传递引入
-- xmake-repo 最新版 v1.3.2（见 mogan xmake/packages/l/libssh2/xmake.lua 注释）。
-- 全平台源码静态构建（同 openssl 的理由）：Windows 无系统 zlib，
-- macOS/Linux 系统 zlib 版本漂移不可控。不依赖 http 配置，--http=n 时同样可用。
-- 注意：若未来 libcurl 开启 zlib config，必须用
--   add_requireconfs("libcurl.zlib", {version = ZLIB_VERSION, system = false, override = true})
-- 统一到同一实例，避免两份静态 zlib 符号冲突 / ninja 引用已不存在的包路径
-- （同 devel/2092.md 的坑）。
local ZLIB_VERSION = "v1.3.2"
if system then
    add_requires("pkgconfig::zlib", {alias="zlib"})
elseif has_config("pin-deps") then
    add_requires("zlib " .. ZLIB_VERSION, {system = false})
else
    add_requires("zlib", {system = false})
end

target ("goldfish") do
    set_languages("c++17")
    set_targetdir("$(projectdir)/bin/")
    set_basename("gf")
    if is_plat("linux") then
        add_syslinks("stdc++")
    end
    if is_plat("macosx") then
        add_frameworks("CoreFoundation")
    end
    if is_plat("wasm") then
        -- preload goldfish stdlib in `bin/goldfish.data`
        add_ldflags("--preload-file goldfish@/goldfish")
        add_ldflags("--preload-file library@/goldfish/library")
    end
    if is_plat("windows") then
        add_syslinks("psapi")
        -- CNG 随机数接口 BCryptGenRandom（src/liii_os.cpp 的 g_urandom）
        add_syslinks("bcrypt")
        add_syslinks("ws2_32")
    end
    add_files ("src/goldfish.cpp")
    add_files ("src/liii_net.cpp")
    add_files ("src/liii_subprocess.cpp")
    add_files ("src/liii_signal.cpp")
    if has_config("http") and not is_plat("wasm") then
        add_files ("src/liii_http.cpp")
        add_defines("GOLDFISH_ENABLE_HTTP")
    end
    add_files ("src/liii_os.cpp")
    add_files ("src/liii_file_lock.cpp")
    add_files ("src/liii_date_time.cpp")
    add_files ("src/liii_path.cpp")
    add_files ("src/liii_path_stat.cpp")
    add_files ("src/liii_psutil.cpp")
    add_files ("src/liii_time.cpp")
    add_files ("src/liii_sort.cpp")
    add_files ("src/liii_string.cpp")
    add_files ("src/liii_string_cursor.cpp")
    add_files ("src/liii_hashlib.cpp")
    add_files ("src/liii_zlib.cpp")
    add_files ("src/liii_base64.cpp")
    add_files ("src/liii_json.cpp")
    add_files ("src/liii_go.cpp")
    add_files ("src/liii_fs_watch.cpp")
    add_files ("src/liii_shutil.cpp")
    add_files ("src/liii_tempfile.cpp")
    add_files ("src/liii_uuid.cpp")
    add_files ("src/scheme_base.cpp")
    add_files ("src/scheme_char.cpp")
    add_files ("src/s7_apply.c", {languages = "c11"})
    add_files ("src/s7_apply_core.c", {languages = "c11"})
    add_files ("src/s7_case.c", {languages = "c11"})
    add_files ("src/s7_implicit_set.c", {languages = "c11"})
    add_files ("src/s7_init_wrappers.c", {languages = "c11"})
    add_files ("src/s7_check_set_cond.c", {languages = "c11"})
    add_files ("src/s7_fx_choose.c", {languages = "c11"})
    add_files ("src/s7_tvec_ops.c", {languages = "c11"})
    add_files ("src/s7.c", {languages = "c11"})
    add_files ("src/s7_string.c", {languages = "c11"})
    add_files ("src/s7_iterator_core.c", {languages = "c11"})
    add_files ("src/s7_number_reader.c", {languages = "c11"})
    add_files ("src/s7_fx.c", {languages = "c11"})
    add_files ("src/s7_do.c", {languages = "c11"})
    add_files ("src/s7_define1.c", {languages = "c11"})
    add_files ("src/s7_fb.c", {languages = "c11"})
    add_files ("src/s7_op_define.c", {languages = "c11"})
    add_files ("src/s7_cond_ops.c", {languages = "c11"})
    add_files ("src/s7_safe.c", {languages = "c11"})
    add_files ("src/s7_tc.c", {languages = "c11"})
    add_files ("src/s7_eval.c", {languages = "c11"})
    add_files ("src/s7_closure.c", {languages = "c11"})
    add_files ("src/s7_arith.c", {languages = "c11"})
    add_files ("src/s7_arith_add.c", {languages = "c11"})
    add_files ("src/s7_arith_submul.c", {languages = "c11"})
    add_files ("src/s7_vector_core.c", {languages = "c11"})
    add_files ("src/s7_vec_api.c", {languages = "c11"})
    add_files ("src/s7_number.c", {languages = "c11"})
    add_files ("src/s7_let_core.c", {languages = "c11"})
    add_files ("src/s7_letrec_gr.c", {languages = "c11"})
    add_files ("src/s7_hash.c", {languages = "c11"})
    add_files ("src/s7_gc.c", {languages = "c11"})
    add_files ("src/s7_eval_args.c", {languages = "c11"})
    add_files ("src/s7_list_core.c", {languages = "c11"})
    add_files ("src/s7_cl_meta.c", {languages = "c11"})
    add_files ("src/s7_equiv_aux.c", {languages = "c11"})
    add_files ("src/s7_fx_tc.c", {languages = "c11"})
    add_files ("src/s7_let_temp.c", {languages = "c11"})
    add_files ("src/s7_safe_closure.c", {languages = "c11"})
    add_files ("src/s7_op_unknown.c", {languages = "c11"})
    add_files ("src/s7_lambda_star.c", {languages = "c11"})
    add_files ("src/s7_api_more.c", {languages = "c11"})
    add_files ("src/s7_closure_make.c", {languages = "c11"})
    add_files ("src/s7_dilambda.c", {languages = "c11"})
    add_files ("src/s7_setters.c", {languages = "c11"})
    add_files ("src/s7_op_let_rem.c", {languages = "c11"})
    add_files ("src/s7_for_map.c", {languages = "c11"})
    add_files ("src/s7_macro_exec_v2.c", {languages = "c11"})
    add_files ("src/s7_do_exec.c", {languages = "c11"})
    add_files ("src/s7_op_cond.c", {languages = "c11"})
    add_files ("src/s7_rec_tc.c", {languages = "c11"})
    add_files ("src/s7_op_tc.c", {languages = "c11"})
    add_files ("src/s7_check_do.c", {languages = "c11"})
    add_files ("src/s7_sort.c", {languages = "c11"})
    add_files ("src/s7_symbol.c", {languages = "c11"})
    add_files ("src/s7_optimize_func.c", {languages = "c11"})
    add_files ("src/s7_optimize_core.c", {languages = "c11"})
    add_files ("src/s7_check_let.c", {languages = "c11"})
    add_files ("src/s7_check_lambda.c", {languages = "c11"})
    add_files ("src/s7_reader.c", {languages = "c11"})
    add_files ("src/s7_error.c", {languages = "c11"})
    add_files ("src/s7_debug.c", {languages = "c11"})

    add_files ("src/s7_init.c", {languages = "c11"})
    add_files ("src/s7_load.c", {languages = "c11"})
    add_files ("src/s7_cond_expand.c", {languages = "c11"})

    add_files ("src/s7_optimizer.c", {languages = "c11"})
    add_files ("src/s7_optimizer_int.c", {languages = "c11"})
    add_files ("src/s7_optimizer_float.c", {languages = "c11"})
    add_files ("src/s7_optimizer_bool.c", {languages = "c11"})
    add_files ("src/s7_optimizer_cell.c", {languages = "c11"})
    add_files ("src/s7_optimizer_syntax.c", {languages = "c11"})
    add_files ("src/s7_c_pointer.c", {languages = "c11"})
    add_files ("src/s7_c_object.c", {languages = "c11"})
    add_files ("src/s7_iterator.c", {languages = "c11"})
    add_files ("src/s7_port.c", {languages = "c11"})
    add_files ("src/s7_slot_lookup.c", {languages = "c11"})
    add_files ("src/s7_lookup_memo.c", {languages = "c11"})
    add_files ("src/s7_op_names.c", {languages = "c11"})
    add_files ("src/s7_scheme_complex.c", {languages = "c11"})
    add_files ("src/s7_scheme_char.c", {languages = "c11"})
    add_files ("src/s7_scheme_write.c", {languages = "c11"})
    add_files ("src/s7_scheme_read.c", {languages = "c11"})
    add_files ("src/s7_liii_bitwise.c", {languages = "c11"})
    add_files ("src/s7_liii_string.c", {languages = "c11"})
    add_files ("src/s7_liii_hash_table.c", {languages = "c11"})
    add_files ("src/s7_liii_list.c", {languages = "c11"})
    add_files ("src/s7_scheme_cxr.c", {languages = "c11"})
    add_files ("src/s7_liii_record.c", {languages = "c11"})
    add_files ("src/s7_liii_vector.c", {languages = "c11"})
    add_files ("src/s7_liii_tree.c", {languages = "c11"})
    add_files ("src/s7_module.c", {languages = "c11"})
    add_files ("src/s7_r7rs_library.c", {languages = "c11"})
    add_files ("src/s7_scheme_inexact.c", {languages = "c11"})
    add_files ("src/s7_scheme_base.c", {languages = "c11"})
    add_files ("src/s7_scheme_file.c", {languages = "c11"})
    add_files ("src/s7_scheme_symbol.c", {languages = "c11"})
    add_files ("src/s7_scheme_predicate.c", {languages = "c11"})
    add_files ("src/s7_scheme_format.c", {languages = "c11"})
    add_files ("src/s7_ctables.c", {languages = "c11"})
    add_files ("src/s7_dtoa.c", {languages = "c11"})
    add_files ("src/s7_continuation.c", {languages = "c11"})
    add_files ("src/s7_scheme_let.c", {languages = "c11"})
    add_files ("src/s7_object_equal.c", {languages = "c11"})
    add_files ("src/s7_object_sequence.c", {languages = "c11"})
    add_files ("src/s7_object_seq_ops.c", {languages = "c11"})
    add_files ("src/s7_object_let.c", {languages = "c11"})
    add_files ("src/s7_starlet.c", {languages = "c11"})
    add_files ("src/s7_c_object_type.c", {languages = "c11"})
    add_files ("src/s7_syntax_rules.c", {languages = "c11"})
    add_files ("src/s7_stacktrace.c", {languages = "c11"})
    add_files ("src/s7_init_opt.c", {languages = "c11"})
    add_files ("src/s7_choosers_init.c", {languages = "c11"})
    add_files ("src/s7_check_recur.c", {languages = "c11"})
    add_files ("src/s7_check_special.c", {languages = "c11"})
    add_files ("src/s7_check_tc.c", {languages = "c11"})
    add_files ("src/s7_fx_tree.c", {languages = "c11"})
    add_files ("src/s7_liii_random.c", {languages = "c11"})
    add_packages("tbox")
    add_packages("argh")
    add_packages("zlib")
    if has_config("http") and not is_plat("wasm") then
        add_packages("cpr")
    end
    if system_curl then
        add_packages("system_libcurl", "system_openssl")
    end

    -- Built-in S7 engine compiler configurations and definitions
    add_defines("WITH_SYSTEM_EXTRAS=0")
    if not is_plat("wasm") then
        add_defines("HAVE_OVERFLOW_CHECKS=0")
    end
    add_defines("WITH_WARNINGS")
    add_defines("WITH_R7RS=1")
    if is_mode("debug") then
        add_defines("S7_DEBUGGING")
    end
    if has_config("lto") then
        set_policy("build.optimization.lto", true)
    end
    if system_curl and is_mode("release") then
        -- Debian 13 安装包体积优化：-Os + function/data sections + --gc-sections + LTO，
        -- 实测把安装后 gf 从 3.68 MB 压到约 2.22 MB（详见打包工作流体积对比）。
        set_optimize("smallest")
        add_cflags("-ffunction-sections", "-fdata-sections")
        add_cxxflags("-ffunction-sections", "-fdata-sections")
        add_ldflags("-Wl,--gc-sections")
        set_policy("build.optimization.lto", true)
    end
    -- Windows-specific compiler configurations for built-in S7 engine
    if is_plat("windows") then
        set_optimize("faster")
        add_cxxflags("/fp:precise")
        add_cxxflags("/utf-8")
        add_cflags("/utf-8")
        add_syslinks("shell32")
        -- PE 默认主线程栈仅 1MB（macOS/Linux 默认 8MB），s7 的 GC mark 递归
        -- （mark_pair/mark_let）对深可达链约每 MB 栈只能扛 1.5 万层：
        -- r7rs/tests/scheme/lazy/delay-force-test.scm 的 5 万元素流遍历
        -- 需 ≥4MB 栈，1MB 下 GC 时爆栈（0xC0000409，CI windowsbuild 失败）。
        -- 提升到 8MB 与 Unix 默认对齐（量化：1MB/2MB 崩溃，4MB/8MB 通过）。
        add_ldflags("/STACK:8388608", {force = true})
        if has_config("reproducible") then
            add_cflags("/experimental:deterministic")
            add_cxxflags("/experimental:deterministic")
            add_ldflags("/Brepro", {force = true})
        end
    end


    -- goldfish domain 保留 goldfish/ 顶层目录安装（与 r7rs/、library/ 等一致），
    -- 使运行库（liii/srfi/hint）与 tests 都在 share/goldfish/goldfish/ 下，
    -- 不再摊平出易与旧根 tests/ 混淆的 share/goldfish/tests（见 issue #1899）。
    add_installfiles("$(projectdir)/(goldfish/**)", {prefixdir = "share/goldfish"})
    add_installfiles("$(projectdir)/(r7rs/**)", {prefixdir = "share/goldfish"})
    add_installfiles("$(projectdir)/(library/**)", {prefixdir = "share/goldfish"})
    add_installfiles("$(projectdir)/(cmark/**)", {prefixdir = "share/goldfish"})
    add_installfiles("$(projectdir)/(bignum/**)", {prefixdir = "share/goldfish"})
    add_installfiles("$(projectdir)/(tui/**)", {prefixdir = "share/goldfish"})
    add_installfiles("$(projectdir)/gfproject.json", {prefixdir = "share/goldfish"})
    add_installfiles("$(projectdir)/node-rules.json", {prefixdir = "share/goldfish"})
    -- 只安装 tools 下子命令的运行时代码（liii/、hint/ 和顶层脚本），不打入其 tests 目录
    add_installfiles("$(projectdir)/(tools/*/liii/**)", {prefixdir = "share/goldfish"})
    add_installfiles("$(projectdir)/(tools/*/hint/**)", {prefixdir = "share/goldfish"})
    add_installfiles("$(projectdir)/(tools/*/*.scm)", {prefixdir = "share/goldfish"})
    add_installfiles("$(projectdir)/(tools/*/*.py)", {prefixdir = "share/goldfish"})
    add_installfiles("$(projectdir)/(tools/*.py)", {prefixdir = "share/goldfish"})
end

if is_plat("wasm") then
target("goldfish_repl_wasm")
    set_kind("binary")
    set_languages("c++17")
    set_targetdir("$(projectdir)/repl/")
    add_files("src/goldfish_repl.cpp")
    add_packages("tbox", "argh")
    add_defines("GOLDFISH_ENABLE_REPL")

    -- Built-in S7 engine compiler configurations and definitions
    add_defines("WITH_SYSTEM_EXTRAS=0")
    -- WASM platform doesn't have HAVE_OVERFLOW_CHECKS=0
    add_defines("WITH_WARNINGS")
    add_defines("WITH_R7RS=1")
    if is_mode("debug") then
        add_defines("S7_DEBUGGING")
    end
    add_ldflags("--preload-file goldfish@/goldfish")
    add_ldflags("--preload-file r7rs@/goldfish/r7rs")
    add_ldflags("--preload-file library@/goldfish/library")
    -- 导出 REPL 相关函数
    add_ldflags("-sEXPORTED_FUNCTIONS=['_eval_string','_get_out','_get_err','_malloc','_free']", {force = true})
    add_ldflags("-sEXPORTED_RUNTIME_METHODS=['UTF8ToString','allocateUTF8']", {force = true})
    add_ldflags("-sINITIAL_MEMORY=134217728", {force = true})
    add_ldflags("-sALLOW_MEMORY_GROWTH=1", {force = true})
    add_ldflags("-sASSERTIONS=1", {force = true})
    -- 生成 js glue code
    set_extension(".js")
end

includes("@builtin/xpack")

xpack ("goldfish")
    if is_plat("windows") then
        set_formats("zip")
    elseif is_plat("macosx") then
        set_formats("targz")
    else
        set_formats("deb", "rpm", "srpm")
    end
    set_author("Da Shen <da@liii.pro>")
    set_license("Apache-2.0")
    set_title("Goldfish Scheme")
    set_description("A Python-like Scheme Interpreter")
    set_homepage("https://gitee.com/LiiiLabs/goldfish")
    add_targets ("goldfish")
    add_sourcefiles("(xmake/**)")
    add_sourcefiles("xmake.lua")
    add_sourcefiles("(src/**)")
    add_sourcefiles("(goldfish/**)")
    add_sourcefiles("(r7rs/**)")
    add_sourcefiles("(library/**)")
    add_sourcefiles("(cmark/**)")
    add_sourcefiles("(bignum/**)")
    add_sourcefiles("(tui/**)")
    add_sourcefiles("(tools/**)")
    add_sourcefiles("(3rdparty/**)")
    -- 排除 libcurl 配方在源码目录内的构建目录（xmake/packages/l/libcurl 用
    -- build-<hash> 做 in-source 构建）：其 CMakeCache.txt 记录了打包机的绝对
    -- 路径，随源码包复制到 deb 构建目录后 CMake 会因缓存路径不匹配而报错
    add_sourcefiles("__remove_(3rdparty/curl-*/build-*/**)")
    add_sourcefiles("(packaging/**)")
    add_sourcefiles("gfproject.json")
    add_sourcefiles("node-rules.json")
    on_load(function (package)
        local format = package:format()
        if format == "rpm" or format == "srpm" then
            -- 自定义 spec：%files 用目录通配而非 -f 精确列表，避免含 % 的
            -- 文件名（如 fs-watch-start%-test.scm）被 rpm 当宏展开导致 File not found
            package:set("specfile", path.join(os.projectdir(), "packaging", "rpm", "goldfish.srpm.spec"))
        elseif format == "deb" and is_debian13_native() then
            package:set("specfile", path.join(os.projectdir(), "packaging", "deb", "debian"))
        end
        if package:with_source() then
            package:set("basename", "goldfish-scheme-src-v$(version)")
        elseif is_plat("windows") then
            package:set("basename", "goldfish-scheme-$(arch)-v$(version)-win")
        elseif is_plat("macosx") then
            package:set("basename", "goldfish-scheme-$(arch)-v$(version)-darwin")
        else
            local distro = os.getenv("GOLDFISH_PACK_DISTRO")
            if distro and distro ~= "" then
                package:set("basename", "goldfish-scheme-$(arch)-v$(version)-" .. distro)
            else
                package:set("basename", "goldfish-scheme-$(arch)-v$(version)")
            end
        end
    end)
