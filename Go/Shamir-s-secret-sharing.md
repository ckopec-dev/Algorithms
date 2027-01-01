# Shamir's Secret Sharing Algorithm in Go

Shamir's Secret Sharing is a cryptographic algorithm that allows a secret to be split into multiple shares, where only a minimum number of shares can reconstruct the original secret.

## Implementation

```go
package main

import (
    "fmt"
    "math/big"
)

// ShamirSecretSharing implements the Shamir's Secret Sharing algorithm
type ShamirSecretSharing struct {
    prime *big.Int
}

// NewShamirSecretSharing creates a new instance with a prime number
func NewShamirSecretSharing(prime *big.Int) *ShamirSecretSharing {
    return &ShamirSecretSharing{prime: prime}
}

// split splits the secret into shares
func (sss *ShamirSecretSharing) Split(secret *big.Int, totalShares, threshold int) []*big.Int {
    // Generate random coefficients for polynomial
    coefficients := make([]*big.Int, threshold-1)
    for i := range coefficients {
        coefficients[i] = new(big.Int).Rand(nil, sss.prime)
    }
    
    // Create shares
    shares := make([]*big.Int, totalShares)
    for i := 0; i < totalShares; i++ {
        x := big.NewInt(int64(i + 1))
        y := new(big.Int).Set(secret) // Start with secret (constant term)
        
        // Evaluate polynomial: f(x) = a0 + a1*x + a2*x^2 + ... + a(n-1)*x^(n-1)
        power := big.NewInt(1)
        for j, coeff := range coefficients {
            power.Mul(power, x)
            term := new(big.Int).Mul(coeff, power)
            y.Add(y, term)
            y.Mod(y, sss.prime)
        }
        
        shares[i] = y
    }
    
    return shares
}

// reconstruct reconstructs the secret from given shares
func (sss *ShamirSecretSharing) Reconstruct(shares map[int]*big.Int, threshold int) *big.Int {
    // Use Lagrange interpolation
    secret := big.NewInt(0)
    
    for i := 0; i < threshold; i++ {
        x_i := big.NewInt(int64(i + 1))
        y_i := shares[i+1]
        
        // Calculate Lagrange basis polynomial L_i(x)
        numerator := big.NewInt(1)
        denominator := big.NewInt(1)
        
        for j := 0; j < threshold; j++ {
            if i != j {
                x_j := big.NewInt(int64(j + 1))
                
                // Add to numerator: (x - x_j)
                temp := new(big.Int).Sub(x_i, x_j)
                numerator.Mul(numerator, temp)
                numerator.Mod(numerator, sss.prime)
                
                // Add to denominator: (x_i - x_j)
                temp = new(big.Int).Sub(x_i, x_j)
                denominator.Mul(denominator, temp)
                denominator.Mod(denominator, sss.prime)
            }
        }
        
        // Calculate modular inverse of denominator
        inv_denominator := new(big.Int).ModInverse(denominator, sss.prime)
        
        // Calculate L_i(0) = numerator * inv_denominator
        lagrange := new(big.Int).Mul(numerator, inv_denominator)
        lagrange.Mod(lagrange, sss.prime)
        
        // Add contribution to secret: y_i * L_i(0)
        term := new(big.Int).Mul(y_i, lagrange)
        secret.Add(secret, term)
        secret.Mod(secret, sss.prime)
    }
    
    return secret
}

// Example usage
func main() {
    // Use a large prime number (2^256 - 189 is a safe prime for this example)
    prime := big.NewInt(0).SetBytes([]byte{0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 
                                          0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff,
                                          0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff,
                                          0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0x13})
    
    // Create secret sharing instance
    sss := NewShamirSecretSharing(prime)
    
    // Original secret (can be any number)
    secret := big.NewInt(42)
    fmt.Printf("Original secret: %s\n", secret.String())
    
    // Split secret into 5 shares, requiring 3 shares to reconstruct
    totalShares := 5
    threshold := 3
    
    shares := sss.Split(secret, totalShares, threshold)
    
    fmt.Printf("\nGenerated %d shares (threshold: %d):\n", totalShares, threshold)
    for i, share := range shares {
        fmt.Printf("Share %d: %s\n", i+1, share.String())
    }
    
    // Reconstruct secret from 3 shares
    fmt.Printf("\nReconstructing secret from 3 shares...\n")
    reconstructedShares := make(map[int]*big.Int)
    reconstructedShares[1] = shares[0]
    reconstructedShares[2] = shares[1]
    reconstructedShares[3] = shares[2]
    
    reconstructedSecret := sss.Reconstruct(reconstructedShares, threshold)
    fmt.Printf("Reconstructed secret: %s\n", reconstructedSecret.String())
    
    // Test with insufficient shares
    fmt.Printf("\nTrying to reconstruct with only 2 shares (should fail)...\n")
    insufficientShares := make(map[int]*big.Int)
    insufficientShares[1] = shares[0]
    insufficientShares[2] = shares[1]
    
    insufficientSecret := sss.Reconstruct(insufficientShares, threshold)
    fmt.Printf("Reconstructed with 2 shares: %s\n", insufficientSecret.String())
    
    // Verify correctness
    if secret.Cmp(reconstructedSecret) == 0 {
        fmt.Println("\n✓ Secret successfully reconstructed!")
    } else {
        fmt.Println("\n✗ Reconstruction failed!")
    }
}
```

## Key Features

1. **Polynomial-based splitting**: Uses a polynomial of degree (threshold-1) to generate shares
2. **Lagrange interpolation**: Reconstructs the secret using Lagrange basis polynomials
3. **Modular arithmetic**: All operations are performed in a finite field (mod prime)
4. **Flexible parameters**: Configurable number of shares and threshold

## How it works

1. **Splitting**: 
   - Create a polynomial with the secret as constant term
   - Generate random coefficients for remaining terms
   - Evaluate polynomial at different x values to create shares

2. **Reconstruction**:
   - Use Lagrange interpolation to reconstruct the polynomial
   - Evaluate polynomial at x=0 to get the original secret

## Security Notes

- The prime number should be large enough for cryptographic security
- Shares should be distributed securely
- The threshold parameter determines how many shares are needed to reconstruct the secret
- All arithmetic is done modulo a large prime to ensure security

This implementation provides a solid foundation for Shamir's Secret Sharing that can be extended with additional features like secure random number generation or different prime number selection methods.