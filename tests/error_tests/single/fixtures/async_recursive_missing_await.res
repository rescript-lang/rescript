let rec f = async (n): int => n == 0 ? 0 : f(n - 1) + 1
