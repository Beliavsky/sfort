/* Array functions called from main.f90 through BIND(C). */
double c_sum(const double *x, int n)
{
    double s = 0;
    for (int i = 0; i < n; i++) s += x[i];
    return s;
}

void c_scale(double *x, int n, double f)
{
    for (int i = 0; i < n; i++) x[i] *= f;
}
