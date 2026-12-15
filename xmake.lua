set_version ("18.11.78")

-- mode
set_allowedmodes("releasedbg", "release", "debug", "profile")
add_rules("mode.releasedbg", "mode.release", "mode.debug", "mode.profile")

-- plat
set_allowedplats("linux", "macosx", "windows", "wasm")

-- proj
set_project("Goldfish Scheme")

-- repo
add_repositories("goldfish-repo xmake")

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


option("system-deps")
    set_description("Use system dependences")
    set_default(false)
    set_values(false, true)
option_end()
local system = has_config("system-deps")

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

-- Built-in S7 engine: compiled directly from source files in src/ (no external package dependency)

local TBOX_VERSION = "1.8.0"
if has_config("tbox") then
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
if has_config("pin-deps") then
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
    add_files ("src/s7.c", {languages = "c11"})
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
    add_files ("src/s7_syntax_rules.c", {languages = "c11"})
    add_files ("src/s7_stacktrace.c", {languages = "c11"})
    add_files ("src/library_liii_random.c", {languages = "c11"})
    add_packages("tbox")
    add_packages("argh")
    add_packages("zlib")
    if has_config("http") and not is_plat("wasm") then
        add_packages("cpr")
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


    add_installfiles("$(projectdir)/goldfish/(srfi/**.scm)", {prefixdir = "share/goldfish"})
    add_installfiles("$(projectdir)/goldfish/(liii/**.scm)", {prefixdir = "share/goldfish"})
    add_installfiles("$(projectdir)/goldfish/(hint/**.scm)", {prefixdir = "share/goldfish"})
    add_installfiles("$(projectdir)/(r7rs/**)", {prefixdir = "share/goldfish"})
    add_installfiles("$(projectdir)/(library/**)", {prefixdir = "share/goldfish"})
    add_installfiles("$(projectdir)/(cmark/**)", {prefixdir = "share/goldfish"})
    add_installfiles("$(projectdir)/(bignum/**)", {prefixdir = "share/goldfish"})
    add_installfiles("$(projectdir)/(tui/**)", {prefixdir = "share/goldfish"})
    add_installfiles("$(projectdir)/gfproject.json", {prefixdir = "share/goldfish"})
    add_installfiles("$(projectdir)/node-rules.json", {prefixdir = "share/goldfish"})
    add_installfiles("$(projectdir)/(tools/**)", {prefixdir = "share/goldfish"})
    add_installfiles("$(projectdir)/goldfish/(tests/**)", {prefixdir = "share/goldfish"})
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
    add_sourcefiles("(tests/**)")
    add_sourcefiles("(tools/**)")
    add_sourcefiles("(3rdparty/**)")
    -- 排除 libcurl 配方在源码目录内的构建目录（xmake/packages/l/libcurl 用
    -- build-<hash> 做 in-source 构建）：其 CMakeCache.txt 记录了打包机的绝对
    -- 路径，随源码包复制到 deb 构建目录后 CMake 会因缓存路径不匹配而报错
    add_sourcefiles("__remove_(3rdparty/curl-*/build-*/**)")
    add_sourcefiles("gfproject.json")
    add_sourcefiles("node-rules.json")
    on_load(function (package)
        local format = package:format()
        -- rpm/srpm 走 srpm 路线：xmake 默认 spec 会从构建命令自动推导出
        -- BuildRequires: xmake / gcc / gcc-c++，而 rpmbuild --rebuild 会强校验。
        -- xmake 与 devtoolset 在 CentOS 7 上都是脚本/SCL 安装（非系统 rpm 包），
        -- 强校验会因 "No Package matching xmake" 失败。这里显式清空 buildrequires，
        -- 构建工具链由打包环境自行保证（CI 容器内已 source devtoolset-9 + xmake）。
        if format == "rpm" or format == "srpm" then
            package:set("buildrequires", {})
            -- 自定义 spec：%files 用目录通配而非 -f 精确列表，避免含 % 的
            -- 文件名（如 fs-watch-start%-test.scm）被 rpm 当宏展开导致 File not found
            package:set("specfile", path.join(os.projectdir(), "packaging", "rpm", "goldfish.srpm.spec"))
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
    -- rpm/srpm（CentOS 7）的 %build：系统 gcc 4.8.5 不支持 C++17，必须先
    -- 启用 devtoolset-9 再 xmake config/build。
    -- 注意：xpack 的 on_buildcmd/on_installcmd 一旦定义就完全接管命令生成，
    -- xmake 不会回退到默认实现（plugins/pack/batchcmds.lua 的 get_*cmds）。
    -- 因此非 rpm 格式必须在 else 分支里显式生成等价于 xpack 默认的命令，
    -- 否则 debian/rules 的 build/install 目标会变成空操作，产出空 deb。
    on_buildcmd(function (package, batchcmds)
        local format = package:format()
        if format == "rpm" or format == "srpm" then
            -- xmake config（即 xmake f）不接受 target 参数，只接选项；target
            -- 在 xmake build 时指定。source devtoolset-9 后 gcc/g++ 已在
            -- PATH 中，无需 export CC/CXX（且 batchcmds 序列化进 spec 时
            -- $(command -v gcc) 会被求值成空字符串）。
            batchcmds:runv("bash", {"-c",
                "source /opt/rh/devtoolset-9/enable 2>/dev/null || true; " ..
                "xmake config -y -m release && xmake build -y goldfish"})
        else
            -- deb 等其余格式：等价于 xpack 默认的 `xmake build -P . -y goldfish`
            batchcmds:runv("xmake", {"build", "-P", ".", "-y", "goldfish"})
        end
    end)
    -- rpm/srpm（CentOS 7）的 %install：xmake install 后删除包内所有 .py。
    -- CentOS 7 rpm 4.11 的 brp-python-bytecompile 用系统 python2.7 对 .py
    -- 字节码编译，而这些 .py 用了 f-string(py3.6+) 会 SyntaxError 导致
    -- %install Bad exit。这些 .py（parse_char_tables.py、stub_*.py 等）
    -- 只是开发辅助脚本，gf 运行时不需要，删除后 brp 无 .py 可编译即通过。
    on_installcmd(function (package, batchcmds)
        local format = package:format()
        if format == "rpm" or format == "srpm" then
            batchcmds:runv("xmake", {"install", "-P", ".", "-y", "-o", "%{buildroot}/%{_exec_prefix}", "goldfish"})
            batchcmds:runv("bash", {"-c", "find %{buildroot} -name '*.py' -delete"})
            batchcmds:runv("bash", {"-c", "find %{buildroot} -name '__pycache__' -type d -exec rm -rf {} +"})
        else
            -- deb 等其余格式：安装到 xpack 的沙箱目录 install_rootdir()。
            -- deb packer 会把该绝对路径替换成 rules 模板的 $(PREFIX)
            -- （即 debian/<pkg>/usr，见 plugins/pack/deb/main.lua 的
            -- _translate_filepath），不能用 rpm 的 %{buildroot} 字面路径。
            batchcmds:runv("xmake", {"install", "-P", ".", "-y", "-o", path(package:install_rootdir()), "goldfish"})
        end
    end)
