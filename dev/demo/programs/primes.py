def primes(n):
    return [p for p in range(2, n) if all(p % d for d in range(2, p))]

print(f"{primes(30)}")
print(primes(10)[9])
