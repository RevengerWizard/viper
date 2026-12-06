#include <stdio.h>
#include "vp_fold.h"
static int bad; static int op;
#define CHECK(c) do{ if(!(c)){ bad++; if(bad<10) printf("FAIL %s a=%d b=%d op=%d\n", #c, a,b,op);} }while(0)
int main(void){
  for(int sg=0; sg<2; sg++){
    FoldTy t = sg?FOLD_I8:FOLD_U8; int lo = sg?-128:0, hi = sg?127:255;
    for(int a=lo;a<=hi;a++) for(int b=lo;b<=hi;b++){
      Val va={.u64=0}, vb={.u64=0}, o;
      if(sg){va.i8=a;vb.i8=b;}else{va.u8=a;vb.u8=b;}
      for(op=FOLD_ADD; op<=FOLD_MOD; op++){
        long r; int ex=0;
        if(op==FOLD_ADD) r=a+b; else if(op==FOLD_SUB) r=a-b; else if(op==FOLD_MUL) r=a*b;
        else { if(!b) ex=2; else r= op==FOLD_DIV? a/b : a%b; }
        FoldRes f = vp_fold_bin(op,t,va,vb,&o);
        if(ex==2) CHECK(f==FOLD_DIV0);
        else if(op<=FOLD_MUL && (r<lo||r>hi)) CHECK(f==FOLD_OVERFLOW);
        else if(op>=FOLD_DIV && sg && a==-128 && b==-1) CHECK(f==FOLD_OVERFLOW);
        else { CHECK(f==FOLD_OK); if(f==FOLD_OK) CHECK((sg? (long)o.i64 : (long)o.u64)==r); }
      }
      if(b>=0&&b<8){ CHECK(vp_fold_bin(FOLD_SHL,t,va,vb,&o)==FOLD_OK);
        CHECK((sg?(long)o.i64:(long)o.u64) == (sg? (long)(int8_t)(a<<b) : (long)(uint8_t)(a<<b)));
        vp_fold_bin(FOLD_SHR,t,va,vb,&o); CHECK((sg?(long)o.i64:(long)o.u64)==(a>>b)); }
      vp_fold_bin(FOLD_LT,t,va,vb,&o); CHECK(o.u64==(a<b));
    }
  }
  Val v,o; v.u64=0; v.i64=300;
  printf("i64 300 -> i8 wrap: %d\n", vp_fold_cast(FOLD_I64,FOLD_I8,v,&o)==FOLD_OK && o.i64==44);
  v.f64=300.7; printf("f64->u8 ovf: %d\n", vp_fold_cast(FOLD_F64,FOLD_U8,v,&o)==FOLD_OVERFLOW);
  v.f64=-3.9; printf("f64->i8 -3: %d\n", vp_fold_cast(FOLD_F64,FOLD_I8,v,&o)==FOLD_OK && o.i64==-3);
  v.f64=1.0; Val z; z.f64=0; printf("1.0/0 div0: %d\n", vp_fold_bin(FOLD_DIV,FOLD_F64,v,z,&o)==FOLD_DIV0);
  v.i64=INT64_MIN; printf("neg min ovf: %d\n", vp_fold_un(FOLD_NEG,FOLD_I64,v,&o)==FOLD_OVERFLOW);
  printf("failures: %d\n", bad); return bad!=0;
}