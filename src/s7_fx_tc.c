#include "s7_internal.h"
#ifndef tick_tc
#define tick_tc(Sc, Op)
#endif
#include "s7_op_tc.h"
#include "s7_fx_tc.h"

s7_pointer fx_tc_case_la(s7_scheme *sc, s7_pointer arg)
{
  op_tc_case_la(sc, arg, 1);
  return(sc->value);
}

s7_pointer fx_tc_case_l2a(s7_scheme *sc, s7_pointer arg)
{
  op_tc_case_la(sc, arg, 2);
  return(sc->value);
}

s7_pointer fx_tc_case_l3a(s7_scheme *sc, s7_pointer arg)
{
  op_tc_case_la(sc, arg, 3);
  return(sc->value);
}

s7_pointer fx_tc_if_a_z_la(s7_scheme *sc, s7_pointer arg)
{
  op_tc_if_a_z_la(sc, arg);
  return(sc->value);
}

s7_pointer fx_tc_if_a_z_l2a(s7_scheme *sc, s7_pointer arg)
{
  op_tc_if_a_z_l2a(sc, arg);
  sc->rec_p1 = sc->unused;
  return(sc->value);
}

s7_pointer fx_tc_if_a_z_l3a(s7_scheme *sc, s7_pointer arg)
{
  op_tc_if_a_z_l3a(sc, arg);
  sc->rec_p1 = sc->unused;
  sc->rec_p2 = sc->unused;
  return(sc->value);
}

s7_pointer fx_tc_if_a_z_if_a_z_la(s7_scheme *sc, s7_pointer arg)
{
  op_tc_if_a_z_if_a_z_la(sc, arg, true);
  return(sc->value);
}

s7_pointer fx_tc_if_a_z_if_a_la_z(s7_scheme *sc, s7_pointer arg)
{
  tick_tc(sc, OP_TC_IF_A_Z_IF_A_LA_Z);
  op_tc_if_a_z_if_a_z_la(sc, arg, false);
  return(sc->value);
}

s7_pointer fx_tc_and_a_if_a_z_la(s7_scheme *sc, s7_pointer arg)
{
  tick_tc(sc, OP_TC_AND_A_IF_A_Z_LA);
  op_tc_if_a_z_if_a_z_la(sc, arg, true);
  return(sc->value);
}

s7_pointer fx_tc_and_a_if_a_la_z(s7_scheme *sc, s7_pointer arg)
{
  tick_tc(sc, OP_TC_AND_A_IF_A_LA_Z);
  op_tc_if_a_z_if_a_z_la(sc, arg, false);
  return(sc->value);
}

s7_pointer fx_tc_if_a_z_if_a_z_l2a(s7_scheme *sc, s7_pointer arg)
{
  op_tc_if_a_z_if_a_z_l2a(sc, arg);
  sc->rec_p1 = sc->unused;
  return(sc->value);
}

s7_pointer fx_tc_if_a_z_if_a_l2a_z(s7_scheme *sc, s7_pointer arg)
{
  tick_tc(sc, OP_TC_IF_A_Z_IF_A_L2A_Z);
  op_tc_if_a_z_if_a_l2a_z(sc, arg);
  sc->rec_p1 = sc->unused;
  return(sc->value);
}

s7_pointer fx_tc_if_a_z_if_a_l3a_l3a(s7_scheme *sc, s7_pointer arg)
{
  op_tc_if_a_z_if_a_l3a_l3a(sc, arg);
  sc->rec_p1 = sc->unused;
  sc->rec_p2 = sc->unused;
  return(sc->value);
}

s7_pointer fx_tc_if_a_z_if_a_z_l3a(s7_scheme *sc, s7_pointer arg)
{
  op_tc_if_a_z_if_a_z_l3a(sc, arg, true);
  sc->rec_p1 = sc->unused;
  sc->rec_p2 = sc->unused;
  return(sc->value);
}

s7_pointer fx_tc_if_a_z_if_a_l3a_z(s7_scheme *sc, s7_pointer arg)
{
  op_tc_if_a_z_if_a_z_l3a(sc, arg, false);
  sc->rec_p1 = sc->unused;
  sc->rec_p2 = sc->unused;
  return(sc->value);
}

s7_pointer fx_tc_let_if_a_z_la(s7_scheme *sc, s7_pointer arg)
{
  op_tc_let_if_a_z_la(sc, arg);
  return(sc->value);
}

s7_pointer fx_tc_let_if_a_z_l2a(s7_scheme *sc, s7_pointer arg)
{
  op_tc_let_if_a_z_l2a(sc, arg);
  sc->rec_p1 = sc->unused;
  return(sc->value);
}

s7_pointer fx_tc_let_cond(s7_scheme *sc, s7_pointer arg)
{
  op_tc_let_cond(sc, arg);
  return(sc->value);
}

s7_pointer fx_tc_cond_a_z_a_l2a_l2a(s7_scheme *sc, s7_pointer arg)
{
  op_tc_cond_a_z_a_l2a_l2a(sc, arg);
  sc->rec_p1 = sc->unused;
  return(sc->value);
}

s7_pointer fx_tc_cond_n(s7_scheme *sc, s7_pointer arg)
{
  op_tc_cond_n(sc, arg);
  return(sc->value);
}
