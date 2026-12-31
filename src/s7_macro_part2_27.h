/* Verbatim preprocessor macro block moved from src/s7.c (included at original position). */

/* ----------------------------------------------
 *             19.0   21.0   23.0   25.0   25.4
 * ----------------------------------------------
 * tpeak        148    114    105    109    110
 * tref        1081    687    459    412    405
 * tlimit      3936   5371   5371    783    774
 * index              1016    967    988    987   998
 * tmock              1145   1042   1031   1033
 * tvect       3408   2464   1669   1457   1482
 * thook       7651   ----   2030   1731   1744
 * tauto                     2048   1760   1792
 * texit                     3094   3093   1831
 * lt          2222   2172   2185   1892   1896
 * s7test             1831   1829   1849   1913  1925
 * dup                3788   2239   2012   1989  2003 [bool_optimize]
 * tread              2421   2408   2241   2251
 * tcopy              5546   2375   2352   2358
 * tload                     2404   2506   2679  2694
 * trclo       8248   2782   2634   2499   2490
 * fbench      2933   2583   2430   2536   2545
 * tmat               3042   2578   2522   2624  2634
 * tsort       3683   3104   2804   2858   2857
 * titer       4550   3349   2985   2917   2929
 * tio                3752   3620   3127   3135
 * tbit        3836   3305   3261   3181   3186
 * tobj               3970   3577   3434   3453
 * teq                4045   3486   3556   3564
 * tmac               4373   4193   4024   3948
 * tcomplex           3869   3844   4215   4212
 * tcase              4793   4430   4376   4387
 * tmap               8774   4541   4380   4375
 * tlet        11.0   6974   5980   4470   4478
 * tfft               7729   4476   4538   4585  4576
 * tshoot             5447   5055   4833   4836
 * tstar              7121   5565   5237   5249  5260 [starlet_set_1]
 * tnum               6013   5396   5402   5394
 * concordance 10.0   6095   5165   5345   5422
 * tlist       9219   7546   6240   5770   5793
 * tari        14.3   12.5   6662   6292   5997  6085 [gc opt_if_b7p opt_p_pi_ss_fvref_direct]
 * trec        19.6   6980   6656   6015   6074
 * tgsl               7802   6282   6208   6221
 * tset                      6260   6278   6284
 * tleft       12.2   9753   7331   6393   6419
 * tmisc                     7614   7130   7131
 * tgc                10.4   7579   7619   7659
 * tclo               8025   8809   7627   7657
 * tlamb                     8003   7920   7926
 * tform                     9992   9626   9034
 * thash              11.7   9479   9283   9192
 * cb          12.9   11.0   9564   9657   9667
 * tmap-hash                        10.3   10.2
 * tgen               11.4   12.1   12.4   12.5  12.6 [malloc?]
 * tall        15.9   15.6   15.6   15.1   15.1
 * timp               24.4   19.6   15.5   15.6
 * tmv                21.9   20.7   16.6   17.7
 * calls              37.5   37.5   37.1   37.4  38.4 [unknown: mus_tap_dpd negate_p_p mus_rand_interp mus_table_lookup_dv -> 0]
 * sg                        55.8   55.3   55.4  56.4 [same?]
 * tbig              175.8  148.1  145.5  145.2
 * ----------------------------------------------
 *
 * t883 -> s7test:
 *    (define (f11) (do ((x 3) (y 2) (i 0 (+ i 1))) ((= i 2) x) (set! x (make-int-vector x y)))): opt_p_ii_ss
 *        not an integer but an int-vector (debugger), but if run #i(2 2 2)!!
 *    type mixup above to t725, if loop_end large -> opt?
 *    maybe no b_i_s if func not restricted to int arg, or if only ints in expr (b_d_s -> b_D_s if float+int as above)
 *
 * if safe func + s7_value -> sc->code clobbered error -- can we use this to warn user? this is misleading -- not itself a bug (apply_mv).
 *   in s7test we're using unsafe functions here even though they claim to be safe, why does the safe case work?
 *   bits for values/eval/eval_c/load_c + flag set if encountered, report if safe_proc (see unsafe-s7.c) but how to avoid check if s7_eval from scheme eval?
 *     use wrappers
 *
 * tmethod? why the (quote ...) in t725 output (not '...)
 *
 * (*s7* scheme-version) possible unnecessary load_string/inits, check #_ funcs via t884, lint
 *   r7rs: string-copy needs to be protected/restored, as does delay, rtst->s7test
 *         problematic: guard (wrong return type)
 *         promise.scm has tests, provide for local?
 *         #;<> is supposed to return nothing(?), what is #;#;? #;3 reads more than it should
 *
 * build-in a repl as in nrepl, so WITH_MAIN is less stupid, maybe nrepl if not too onerous
 *    repl.scm is ca 4 times bigger, and will require libc -> s7.c for shell control etc
 *
 * [do_tree again -- instrumented...]
 *
 * old, maybe someday:
 *   fx_chooser can't depend on is_defined_global because it sees args before possible local bindings, get rid of these if possible
 *   the fx_tree->fx_tree_in etc routes are a mess (redundant and flags get set at pessimal times)
 *   use optn pointers for if branches (also on existing cases -- many ops can be removed)
 *     the rec_p1 swap can collapse funcs in oprec_if_a_opla_aq_a and presumably elsewhere
 *     extend oprec_i* and also to oprec_p[air]* where base p is protected but locals need not be?
 *     tc_if_a_z_la et al in check_tc_cond et al need code merge
 *     recur_if_a_a_if_a_a_la_la needs the 3 other choices (true_quits etc) and combined
 *     op_recur_if_a_a_opa_la_laq op_recur_if_a_a_opla_la_laq can use existing if_and_cond blocks, need cond cases
 *   see s7-ffi.html 2631 -- needs rewrite!
 *     unsafe: apply-values values sort! apply [maybe because fx* does not protect against values, sc->code change in apply syntax etc]
 *     unsafe: s7_apply_function s7_values s7_call s7_eval s7_eval_c_string, only phase-vocoder is unsafe in clm2xen.c
 *     ffitest examples of unsafe funcs, for-each/map/member/assoc with push?
 *     t101-5|6|13|16 trouble fx_safe_thunk_a opt_p_pp_ff etc if unsafe->semisafe or safe (see 29-Mar)
 *   tree_set_memq et al with #_*? also begin_set* [search is done by hand -- can c_funcs have a tag? what about big_symbol tag]
 *     there's room for int32_t in cell func
 */


/* ========================================== format bridge functions ========================================== */

