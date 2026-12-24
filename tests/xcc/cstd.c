/* SPDX-License-Identifier: GPL-3.0-or-later */
/*
 * cstd.c: <ctype.h>, <stdlib.h>'s conversions, sort and search, <inttypes.h>,
 * <locale.h> and <time.h> of xcc's library (src/lib/libc) against the host's.
 * Each check is a hash of the answers to random inputs. What C leaves open is
 * not asked: rand's sequence, endptr after an unsupported base, the locale "".
 */
#define _DEFAULT_SOURCE
#include <ctype.h>
#include <errno.h>
#include <inttypes.h>
#include <limits.h>
#include <locale.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>

const int ncheck = 5;

static unsigned long long h, rs;
static void mix(long long v){h=(h^(unsigned long long)v)*1099511628211ull;}
static void mixs(const char*s){while(*s)mix((unsigned char)*s++);mix(-1);}
static unsigned long long rnd(void){rs^=rs<<13;rs^=rs>>7;rs^=rs<<17;return rs;}
static int ci(const void*a,const void*b){int x=*(const int*)a,y=*(const int*)b;return (x>y)-(x<y);}
struct k{int key,seq;char p[5];};
static int ck(const void*a,const void*b){int x=((const struct k*)a)->key,y=((const struct k*)b)->key;return (x>y)-(x<y);}
uint64_t
check(int k)
{
  h=14695981039346656037ull;rs=88172645463325252ull;
  switch(k){
  case 0:{

  for(int c=-1;c<256;c++){mix(!!isalpha(c));mix(!!isdigit(c));mix(!!isalnum(c));mix(!!isspace(c));mix(!!isupper(c));mix(!!islower(c));mix(!!isxdigit(c));mix(!!isprint(c));mix(!!ispunct(c));mix(!!iscntrl(c));mix(!!isgraph(c));mix(!!isblank(c));mix(toupper(c));mix(tolower(c));}
  break;}
  case 1:{
  static const char*al=" \t+-0123456789xXbBaAfFzZg.";
  for(int it=0;it<600;it++){
    char b[90];int n=rnd()%(it&1?80:24);
    for(int i=0;i<n;i++)b[i]=al[rnd()%strlen(al)];
    if(it%3==0){n=0;if(rnd()&1)b[n++]=' ';if(rnd()&1)b[n++]=rnd()&1?'-':'+';int r=rnd()%4;if(r==1){b[n++]='0';b[n++]='x';}if(r==2){b[n++]='0';b[n++]='b';}if(r==3)b[n++]='0';int d=rnd()%70;for(int i=0;i<d;i++)b[n++]="0123456789abcdef"[rnd()%(r==2?2:16)];}
    b[n]=0;int base=rnd()%40-1;if(it&2)base=(int[]){0,2,8,10,16,36}[rnd()%6];
    char*e=b;int bad=base==1||base<0||base>36;
    errno=7;long a=strtol(b,&e,base);mix(a);mix(errno);mix(bad?0:e-b);
    errno=0;unsigned long u=strtoul(b,&e,base);mix(u);mix(errno);mix(bad?0:e-b);
    errno=7;long long l=strtoll(b,&e,base);mix(l);mix(errno);mix(bad?0:e-b);
    errno=7;unsigned long long q=strtoull(b,&e,base);mix(q);mix(errno);mix(bad?0:e-b);
    errno=0;mix(strtoimax(b,&e,base));mix(errno);mix(strtoumax(b,&e,base));mix(bad?0:e-b);
    errno=0;mix(atoi(b));mix(atol(b));mix(atoll(b));
  }
  {const char*l[]={"9223372036854775807","9223372036854775808","-9223372036854775808","-9223372036854775809","18446744073709551615","18446744073709551616","-18446744073709551615","-1","0x","0xg","0b2","  -0x10"};
   for(int i=0;i<12;i++){char*e;errno=0;mix(strtol(l[i],&e,0));mix(errno);mix(e-l[i]);errno=0;mix(strtoul(l[i],&e,0));mix(errno);mix(e-l[i]);errno=0;mix(strtoll(l[i],&e,0));mix(errno);errno=0;mix(strtoull(l[i],&e,0));mix(errno);}}
  break;}
  case 2:{
  mix(abs(-5));mix(labs(LONG_MIN+1));mix(llabs(-9LL));mix(imaxabs(-77));
  for(int it=0;it<40;it++){
    static struct k a[120];static int v[120];int n=rnd()%(it%10?40:120),m=1+rnd()%(it&1?5:1000);
    for(int i=0;i<n;i++){a[i].key=rnd()%m;a[i].seq=i;v[i]=a[i].key;a[i].p[0]=(char)('a'+i%26);a[i].p[1]=0;}
    qsort(a,n,sizeof *a,ck);qsort(v,n,sizeof *v,ci);
    for(int i=0;i<n;i++){mix(a[i].key);mix(a[i].seq);mix(v[i]);mixs(a[i].p);}
    int key=rnd()%m;int*f=bsearch(&key,v,n,sizeof *v,ci);mix(f?*f:-1);
  }
  break;}
  case 3:{
  mixs(setlocale(LC_ALL,0));mix(setlocale(LC_ALL,"C")!=0);mix(setlocale(LC_ALL,"xx_XX")!=0);mixs(setlocale(LC_NUMERIC,"POSIX"));
  struct lconv*c=localeconv();mixs(c->decimal_point);mixs(c->thousands_sep);mixs(c->grouping);mixs(c->currency_symbol);mixs(c->negative_sign);mix(c->frac_digits);mix(c->int_n_sign_posn);mix(c->int_frac_digits);mix(c->p_cs_precedes);
  break;}
  case 4:{
  static const char*fm="%a|%A|%b|%B|%c|%C|%d|%D|%e|%F|%g|%G|%h|%H|%I|%j|%m|%M|%n|%p|%r|%R|%S|%t|%T|%u|%U|%V|%w|%W|%x|%X|%y|%Y|%%|%Ec|%Od";
  for(int it=0;it<300;it++){
    time_t t=(long long)(rnd()%(it&1?4000000000ull:200000000000ull))-(it&1?2000000000ll:60000000000ll);
    if(it<200)t=(it-100)*86400ll*3+(it%2);
    struct tm x;gmtime_r(&t,&x);
    mix(x.tm_sec);mix(x.tm_min);mix(x.tm_hour);mix(x.tm_mday);mix(x.tm_mon);mix(x.tm_year);mix(x.tm_wday);mix(x.tm_yday);mix(x.tm_isdst);
    char s[400];size_t n=strftime(s,sizeof s,fm,&x);mix(n);mixs(s);
    mix(strftime(s,1+rnd()%20,"%A %c",&x));
    if(x.tm_year>-800&&x.tm_year<8000){mixs(asctime(&x));mixs(asctime(gmtime(&t)));}
    mix(timegm(&x)==t);
    struct tm y={0};y.tm_year=(int)(rnd()%400)-100;y.tm_mon=(int)(rnd()%100)-50;y.tm_mday=(int)(rnd()%1000)-500;y.tm_hour=(int)(rnd()%200)-100;y.tm_min=(int)(rnd()%2000)-1000;y.tm_sec=(int)(rnd()%200000)-100000;
    mix(timegm(&y));mix(y.tm_sec);mix(y.tm_min);mix(y.tm_hour);mix(y.tm_mday);mix(y.tm_mon);mix(y.tm_year);mix(y.tm_wday);mix(y.tm_yday);
    mix(difftime(t,t/3)==(double)(t-t/3));
  }
  break;}
  }
  return h;
}
