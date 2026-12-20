struct s { int a; } sv;
int g(int k)
{
    return (k ? sv : 1).a;
}
