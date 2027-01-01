// PARAM: --enable ana.int.interval_set --set ana.context.gas_value 10 --enable ana.context.gas_thread_full
// As 11, but a thread starts with full gas, however deep its creation is. So it analyzes procedure(9) precisely, also
// when created two calls deep, where it would otherwise start with a gas of 7.
#include <pthread.h>
#include <goblint.h>

int f(int i)
{
  if (i == 0)
  {
    return 1;
  }
  if (i > 0)
  {
    return f(i - 1);
  }
  return 11;
}

int g(int i)
{
  if (i == 0)
  {
    return 2;
  }
  if (i > 0)
  {
    return g(i - 1);
  }
  return 12;
}

int h(int i)
{
  if (i == 0)
  {
    return 3;
  }
  if (i > 0)
  {
    return g(i - 1);
  }
  return 13;
}

int procedure(int num_iterat)
{
  int res1 = f(num_iterat);
  int res2 = g(num_iterat);
  int res3 = h(num_iterat);
  int res4 = h(num_iterat);
  return res1 + res2 + res3 + res4;
}

void *t_sens(void *arg)
{
  int result = procedure(9);
  __goblint_check(result == 7);
  return NULL;
}

void create2()
{
  pthread_t id;
  pthread_create(&id, NULL, t_sens, NULL);
}

void create1()
{
  create2();
}

int main()
{
  pthread_t id;

  pthread_create(&id, NULL, t_sens, NULL);
  create1();
  return 0;
}
