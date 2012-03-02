#include <R.h>
void rplimits(double *h1l, double *hl, double *q, int *num, double *rp)
{
    double fl[*num], fu[*num];
    double facl = 1 / (1 - *q * hl[0]);
    double p = 1 - *q;

    fl[0] = h1l[0] * p * facl;
    fu[0] = 0;
    rp[0] = 1;

    for(int i = 1; i <= *num; i++)
    {
        fl[i] = 0;
        fu[i] = 0;
        rp[i] = 0;
        for(int j = 1; j <= i; j++)
        {
            fl[i] += hl[j] * fl[i-j];
            fu[i] += hl[j-1] * fu[i-j];
        }
        fl[i] *= *q * facl;
        fu[i] *= *q;
        fl[i] += h1l[i] * p * facl;
        fu[i] += h1l[i] * p;
        rp[i] = rp[i-1] - 0.5 * fu[i-1];
        //rp[i] -= 0.5 * ((i != *num) ? fl[i-1] : 0);
        rp[i] -= 0.5 * ((i == 1) ? 1 : fl[i-2]);
    }
}
