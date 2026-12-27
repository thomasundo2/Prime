// This file will be used to interface with OCaml LLVM
#include <stdio.h>
#include <gmp.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>
#include "structs.h"


void printl(mpz_t n)
{
    mpz_out_str(stdout, 10, n);
    printf("\n");
}

int rand_func(mpz_t rnd, mpz_t seed, mpz_t max)
{
    /*rand() into mpzt*/
    mpz_t newseed; /* a copy, so the caller's seed doesn't change */
    mpz_init_set(newseed, seed);
    if(mpz_sgn(newseed) == 0)
    {
        srand(time(0));
        mpz_set_ui(newseed, rand());
    }

    gmp_randstate_t state; /*intialize state */

    gmp_randinit_mt(state); /* set set state to use the Mersenne Twister Algorithm */
    gmp_randseed(state, newseed); /*seed the state using user input*/

    mpz_urandomm(rnd, state, max); /*generate random int*/

    gmp_randclear(state);
    mpz_clear(newseed);
    return(0);
}

char *sub(char *left, char *right)
{
    mpz_t n1;
    mpz_t n2;
    mpz_init(n1);
    mpz_init(n2);
    if (mpz_set_str(n1, left, 10) != 0){
        printf("Failed to assign number");
        mpz_clear(n1);
        mpz_clear(n2);
        exit(1);
    }
    if (mpz_set_str(n2, right, 10) != 0) {
        printf("Failed to assign number");
        mpz_clear(n1);
        mpz_clear(n2);
        exit(1);
    }
    mpz_sub(n1, n1, n2);
    char *ret_str = mpz_get_str(NULL, 10, n1);
    mpz_clear(n1);
    mpz_clear(n2);
    return ret_str;
}

int eq_func(mpz_t x, mpz_t y){
    if(mpz_cmp(x, y) == 0){
        return 1;
    }
    else{
        return 0;
    }
}

int neq_func(mpz_t x, mpz_t y){
    if(mpz_cmp(x, y) == 0){
        return 0;
    }
    else{
        return 1;
    }
}

int lth_func(mpz_t x, mpz_t y){
    if(mpz_cmp(x, y) < 0){
        return 1;
    }
    else{
        return 0;
    }
}

int gth_func(mpz_t x, mpz_t y){
    if(mpz_cmp(x, y) > 0){
        return 1;
    }
    else{
        return 0;
    }
}

int leq_func(mpz_t x, mpz_t y){
    if(mpz_cmp(x, y) <= 0){
        return 1;
    }
    else{
        return 0;
    }
}

int geq_func(mpz_t x, mpz_t y){
    if(mpz_cmp(x, y) >= 0){
        return 1;
    }
    else{
        return 0;
    }
}

int lnot_func(mpz_t out, mpz_t in){
    if(mpz_sgn(in) == 0)
    {
        mpz_set_str(out, "1", 10);
    }
    else
    {
        mpz_set_str(out, "0", 10);
    }
    return 0;
}

/* A negative power is a fraction, and lints drop the fraction, so 2 to the -1 is 0.
   Only 1 and -1 stay whole: their negative powers equal their positive ones. */
int pow_func(mpz_t out, mpz_t base, int exp)
{
    if(exp < 0 && mpz_cmpabs_ui(base, 1) > 0)
    {
        mpz_set_ui(out, 0);
    }
    else
    {
        mpz_pow_ui(out, base, labs((long) exp));
    }
    return(0);
}

int and_func(mpz_t x, mpz_t y){
    if(mpz_sgn(x) == 0 || mpz_sgn(y) == 0)
    {
      return 0;
    }
    else 
    {
      return 1;
    }
}

int or_func(mpz_t x, mpz_t y){
    if(mpz_sgn(x) == 0 && mpz_sgn(y) == 0)
    {
      return 0;
    }
    else
    {
      return 1;
    }
}

#ifdef BUILD_TEST
int main()
{

    // Create a lint through assignment to an id
    // char *id1 = "1934759237458927349587234858395728";
    // printf("n = ");
    // printl(id1);
    // printf("\n");

    // // Do some operation(s) on lint
    // printf("Squaring:\n");
    // char *fun = pow(id1, 2);
    // printf("%s", fun);
    // printf("\n");


    // printf("Adding\n");
    // char *added = add("4035273409750284735027430528934750", "139487619823469187364916398427");
    // printf("%s", added);
    // printf("\n");

    // // clean up
    // free(fun);
    // free(added);
    return 0;
}
#endif
