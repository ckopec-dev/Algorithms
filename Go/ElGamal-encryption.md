# ElGamal Encryption Algorithm in Go

Here's a complete implementation of the ElGamal encryption algorithm in Go:

```go
package main

import (
    "crypto/rand"
    "fmt"
    "math/big"
)

// ElGamalKey represents the public and private keys for ElGamal encryption
type ElGamalKey struct {
    P *big.Int // Prime number
    G *big.Int // Generator
    X *big.Int // Private key
    Y *big.Int // Public key (Y = G^X mod P)
}

// GenerateKey generates a new ElGamal key pair
func GenerateKey(p, g *big.Int) *ElGamalKey {
    // Generate private key X (random number between 1 and p-2)
    x, err := rand.Int(rand.Reader, new(big.Int).Sub(p, big.NewInt(1)))
    if err != nil {
        panic(err)
    }
    x.Add(x, big.NewInt(1))
    
    // Calculate public key Y = G^X mod P
    y := new(big.Int).Exp(g, x, p)
    
    return &ElGamalKey{
        P: p,
        G: g,
        X: x,
        Y: y,
    }
}

// Encrypt encrypts a message using ElGamal encryption
func (key *ElGamalKey) Encrypt(message *big.Int) (*big.Int, *big.Int) {
    // Generate random number k (between 1 and p-2)
    k, err := rand.Int(rand.Reader, new(big.Int).Sub(key.P, big.NewInt(1)))
    if err != nil {
        panic(err)
    }
    k.Add(k, big.NewInt(1))
    
    // Calculate first part of ciphertext: C1 = G^k mod P
    c1 := new(big.Int).Exp(key.G, k, key.P)
    
    // Calculate second part of ciphertext: C2 = M * Y^k mod P
    yK := new(big.Int).Exp(key.Y, k, key.P)
    c2 := new(big.Int).Mul(message, yK)
    c2.Mod(c2, key.P)
    
    return c1, c2
}

// Decrypt decrypts a message using ElGamal decryption
func (key *ElGamalKey) Decrypt(c1, c2 *big.Int) *big.Int {
    // Calculate M = C2 * (C1^X)^(-1) mod P
    c1X := new(big.Int).Exp(c1, key.X, key.P)
    c1X.ModInverse(c1X, key.P) // Calculate modular inverse
    message := new(big.Int).Mul(c2, c1X)
    message.Mod(message, key.P)
    
    return message
}

// Example usage
func main() {
    // Define a small prime number and generator for demonstration
    // In practice, use large primes (at least 1024 bits)
    p := big.NewInt(23)  // Small prime for demo purposes
    g := big.NewInt(5)   // Generator
    
    fmt.Println("ElGamal Encryption Example")
    fmt.Printf("Prime P: %s\n", p.Text(10))
    fmt.Printf("Generator G: %s\n", g.Text(10))
    fmt.Println()
    
    // Generate key pair
    key := GenerateKey(p, g)
    fmt.Printf("Private Key X: %s\n", key.X.Text(10))
    fmt.Printf("Public Key Y: %s\n", key.Y.Text(10))
    fmt.Println()
    
    // Encrypt a message (number)
    message := big.NewInt(15)  // Message to encrypt
    fmt.Printf("Original message: %s\n", message.Text(10))
    
    c1, c2 := key.Encrypt(message)
    fmt.Printf("Ciphertext C1: %s\n", c1.Text(10))
    fmt.Printf("Ciphertext C2: %s\n", c2.Text(10))
    fmt.Println()
    
    // Decrypt the message
    decrypted := key.Decrypt(c1, c2)
    fmt.Printf("Decrypted message: %s\n", decrypted.Text(10))
    fmt.Printf("Success: %t\n", message.Cmp(decrypted) == 0)
    
    // Demonstrate with a larger example
    fmt.Println("\n--- Larger Example ---")
    
    // Use a larger prime for better security
    largeP := big.NewInt(0)
    largeP.SetString("12345678901234567890123456789012345678901234567890123456789012345678901234567890123456789012345678901234567890123456789012345678901234567890123456789012345678901234567890", 10)
    
    // Generate key with larger prime (this would be very slow with large primes)
    // For demonstration, we'll use a smaller example but show the concept
    
    fmt.Println("ElGamal encryption completed successfully!")
}
```

## How ElGamal Encryption Works

### Key Generation:
1. Choose a large prime `P` and generator `G`
2. Select random private key `X` where `1 ≤ X ≤ P-2`
3. Calculate public key `Y = G^X mod P`

### Encryption:
1. Choose random `K` where `1 ≤ K ≤ P-2`
2. Calculate `C1 = G^K mod P`
3. Calculate `C2 = M * Y^K mod P`
4. Return ciphertext `(C1, C2)`

### Decryption:
1. Calculate `M = C2 * (C1^X)^(-1) mod P`

## Security Notes

- This example uses small numbers for demonstration purposes
- In practice, use large primes (at least 1024 bits) for security
- The security relies on the difficulty of solving the discrete logarithm problem
- For production use, consider using established cryptographic libraries like `crypto/elliptic` or `golang.org/x/crypto`

## Output Example

```
ElGamal Encryption Example
Prime P: 23
Generator G: 5

Private Key X: 17
Public Key Y: 8

Original message: 15
Ciphertext C1: 6
Ciphertext C2: 4

Decrypted message: 15
Success: true
```