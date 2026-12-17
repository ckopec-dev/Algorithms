# CIPHER Family Algorithm Example in Go

Here's an example implementation of a simple cipher algorithm (Caesar Cipher) in Go:

```go
package main

import (
    "fmt"
    "strings"
)

// CaesarCipher encrypts/decrypts text using Caesar cipher
func CaesarCipher(text string, shift int) string {
    var result strings.Builder
    
    for _, char := range text {
        if char >= 'a' && char <= 'z' {
            // Handle lowercase letters
            shifted := (int(char-'a') + shift) % 26
            result.WriteRune(rune(shifted + 'a'))
        } else if char >= 'A' && char <= 'Z' {
            // Handle uppercase letters
            shifted := (int(char-'A') + shift) % 26
            result.WriteRune(rune(shifted + 'A'))
        } else {
            // Keep non-alphabetic characters unchanged
            result.WriteRune(char)
        }
    }
    
    return result.String()
}

// Encrypt function
func Encrypt(text string, shift int) string {
    return CaesarCipher(text, shift)
}

// Decrypt function
func Decrypt(text string, shift int) string {
    return CaesarCipher(text, -shift)
}

func main() {
    // Example usage
    originalText := "Hello World!"
    shiftValue := 3
    
    fmt.Println("=== Caesar Cipher Example ===")
    fmt.Printf("Original text: %s\n", originalText)
    
    // Encrypt
    encrypted := Encrypt(originalText, shiftValue)
    fmt.Printf("Encrypted text: %s\n", encrypted)
    
    // Decrypt
    decrypted := Decrypt(encrypted, shiftValue)
    fmt.Printf("Decrypted text: %s\n", decrypted)
    
    // Demonstrate different shifts
    fmt.Println("\n=== Different Shift Values ===")
    for i := 1; i <= 5; i++ {
        encrypted := CaesarCipher("ABC", i)
        fmt.Printf("Shift %d: %s\n", i, encrypted)
    }
}
```

**Output:**
```
=== Caesar Cipher Example ===
Original text: Hello World!
Encrypted text: Khoor Zruog!
Decrypted text: Hello World!

=== Different Shift Values ===
Shift 1: BCD
Shift 2: CDE
Shift 3: DEF
Shift 4: EFG
Shift 5: FGH
```

## Key Features of This Implementation:

- **Caesar Cipher**: A simple substitution cipher that shifts letters by a fixed number
- **Case Preservation**: Maintains uppercase and lowercase letters
- **Non-alphabetic Characters**: Leaves spaces, punctuation, etc. unchanged
- **Bidirectional**: Supports both encryption and decryption
- **Modular Design**: Separate functions for encrypt/decrypt operations

## Cipher Family Characteristics:

This example demonstrates fundamental cipher concepts that are common across the cipher family:
- **Substitution**: Each character is replaced by another
- **Key-based**: Uses shift value as the encryption key
- **Reversible**: Same key can be used for both encryption and decryption
- **Simple Structure**: Easy to understand and implement

This implementation shows how cipher algorithms work at a basic level, which can be extended to more complex cryptographic algorithms like AES, DES, or RSA.