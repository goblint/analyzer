// CRAM
struct inner { int a; };
struct pair { int x; struct inner in; };

int main() {
  int n;
  struct pair s;
  if (n < 0 || n > 100)
    return 0;
  s.x = n;
  s.in.a = n + 1;
  while (s.x > 0) {
    s.x--;
    s.in.a--;
  }
  return s.in.a;
}
