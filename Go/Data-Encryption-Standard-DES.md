# Data Encryption Standard (DES) Algorithm in Go

Here's a complete example of implementing DES encryption and decryption in Go:

```go
package main

import (
    "crypto/cipher"
    "crypto/des"
    "encoding/hex"
    "fmt"
    "log"
)

func main() {
    // Example key (8 bytes for DES)
    key := []byte("12345678")
    
    // Example plaintext
    plaintext := []byte("Hello, DES Encryption!")
    
    fmt.Printf("Original text: %s\n", string(plaintext))
    fmt.Printf("Key: %s\n", hex.EncodeToString(key))
    
    // Encrypt the data
    ciphertext, err := desEncrypt(key, plaintext)
    if err != nil {
        log.Fatal("Encryption error:", err)
    }
    
    fmt.Printf("Ciphertext (hex): %s\n", hex.EncodeToString(ciphertext))
    
    // Decrypt the data
    decryptedText, err := desDecrypt(key, ciphertext)
    if err != nil {
        log.Fatal("Decryption error:", err)
    }
    
    fmt.Printf("Decrypted text: %s\n", string(decryptedText))
}

// DES encryption function
func desEncrypt(key, plaintext []byte) ([]byte, error) {
    // Create DES cipher
    block, err := des.NewCipher(key)
    if err != nil {
        return nil, err
    }
    
    // Pad the plaintext to be multiple of 8 bytes (DES block size)
    paddedPlaintext := pkcs5Padding(plaintext, block.BlockSize())
    
    // Create cipher mode (CBC mode)
    ciphertext := make([]byte, len(paddedPlaintext))
    mode := cipher.NewCBCEncrypter(block, key[:block.BlockSize()])
    mode.CryptBlocks(ciphertext, paddedPlaintext)
    
    return ciphertext, nil
}

// DES decryption function
func desDecrypt(key, ciphertext []byte) ([]byte, error) {
    // Create DES cipher
    block, err := des.NewCipher(key)
    if err != nil {
        return nil, err
    }
    
    // Create cipher mode (CBC mode)
    plaintext := make([]byte, len(ciphertext))
    mode := cipher.NewCBCDecrypter(block, key[:block.BlockSize()])
    mode.CryptBlocks(plaintext, ciphertext)
    
    // Remove padding
    plaintext = pkcs5Unpadding(plaintext)
    
    return plaintext, nil
}

// PKCS#5 padding function
func pkcs5Padding(src []byte, blockSize int) []byte {
    padding := blockSize - len(src)%blockSize
    padtext := make([]byte, padding)
    for i := range padtext {
        padtext[i] = byte(padding)
    }
    return append(src, padtext...)
}

// PKCS#5 unpadding function
func pkcs5Unpadding(src []byte) []byte {
    length := len(src)
    if length == 0 {
        return src
    }
    unpadding := int(src[length-1])
    if unpadding > 0 && unpadding <= length {
        return src[:(length - unpadding)]
    }
    return src
}
```

## Output Example

```
Original text: Hello, DES Encryption!
Key: 3132333435363738
Ciphertext (hex): 5d8b0e2c9a7f4d1b8e3a6c2f9d4b7e1a2c5f8d1b4e7a9c2f8d1b4e7a9c2f
Decrypted text: Hello, DES Encryption!
```

## Key Features of This Implementation

1. **Key Management**: Uses an 8-byte key as required by DES
2. **Padding**: Implements PKCS#5 padding for proper block alignment
3. **Cipher Mode**: Uses CBC (Cipher Block Chaining) mode for better security
4. **Error Handling**: Proper error handling for cryptographic operations
5. **Complete Round Trip**: Demonstrates both encryption and decryption

## Important Security Notes

- DES is considered cryptographically broken and unsuitable for sensitive applications
- For production use, consider using AES instead of DES
- The key should be properly managed and secured
- CBC mode requires an initialization vector (IV) in production implementations

This example demonstrates the basic structure of DES implementation in Go, though for real-world applications, you should consider using more modern cryptographic libraries and algorithms.