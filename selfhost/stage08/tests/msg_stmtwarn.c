int sign(int x)
{
    if (x > 0)
        return 1;
    if (x < 0)
        return -1;
}

int find(int *a, int n, int v)
{
    int i;
    for (i = 0; i < n && a[i] != v; i++);
        return i;
}

int same(int a, int b)
{
    if (a = b)
        return 1;
    a == b;
    return 0;
}
