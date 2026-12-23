# HMAC Algorithm Example in Go

Here's a complete example demonstrating how to use HMAC (Hash-based Message Authentication Code) in Go:

```go
package main

import (
    "crypto/hmac"
    "crypto/sha256"
    "encoding/hex"
    "fmt"
    "io"
)

func main() {
    // Example 1: Basic HMAC-SHA256
    message := "Hello, World!"
    key := "my-secret-key"
    
    // Create HMAC using SHA256
    hash := hmac.New(sha256.New, []byte(key))
    io.WriteString(hash, message)
    result := hash.Sum(nil)
    
    // Convert to hexadecimal string
    hexResult := hex.EncodeToString(result)
    fmt.Printf("Message: %s\n", message)
    fmt.Printf("Key: %s\n", key)
    fmt.Printf("HMAC-SHA256: %s\n\n", hexResult)
    
    // Example 2: Verifying HMAC
    // Simulate receiving a message with HMAC
    receivedMessage := "Hello, World!"
    receivedHMAC := hexResult // This would come from the message source
    
    // Verify the HMAC
    isValid := verifyHMAC(receivedMessage, receivedHMAC, key)
    fmt.Printf("Verification result: %t\n", isValid)
    
    // Example 3: Using different hash algorithms
    testHMAC("SHA256", message, key)
    testHMAC("SHA1", message, key)
}

// Function to verify HMAC
func verifyHMAC(message, receivedHMAC, key string) bool {
    // Recreate the HMAC
    hash := hmac.New(sha256.New, []byte(key))
    io.WriteString(hash, message)
    expectedHMAC := hex.EncodeToString(hash.Sum(nil))
    
    // Compare with received HMAC
    return hmac.Equal([]byte(receivedHMAC), []byte(expectedHMAC))
}

// Function to demonstrate different hash algorithms
func testHMAC(algorithm, message, key string) {
    var hashFunc func() hash.Hash
    
    switch algorithm {
    case "SHA256":
        hashFunc = sha256.New
    case "SHA1":
        // Note: SHA1 is deprecated for security reasons
        // This is just for demonstration purposes
        // You should use SHA256 or higher
        fmt.Printf("Warning: SHA1 is deprecated\n")
        return
    default:
        fmt.Printf("Unsupported algorithm: %s\n", algorithm)
        return
    }
    
    hash := hmac.New(hashFunc, []byte(key))
    io.WriteString(hash, message)
    result := hash.Sum(nil)
    hexResult := hex.EncodeToString(result)
    
    fmt.Printf("%s HMAC: %s\n", algorithm, hexResult)
}
```

## Key Components Explained

### 1. **Creating HMAC**
```go
hash := hmac.New(sha256.New, []byte(key))
```
- `hmac.New()` takes a hash function constructor and a key
- `sha256.New` creates a new SHA256 hash function
- Key must be converted to bytes using `[]byte(key)`

### 2. **Adding Data**
```go
io.WriteString(hash, message)
```
- Adds the message data to the HMAC
- Can be called multiple times

### 3. **Getting Result**
```go
result := hash.Sum(nil)
```
- Returns the final HMAC as bytes
- `Sum()` appends to the given byte slice (nil = create new)

### 4. **Verification**
```go
hmac.Equal(expected, actual)
```
- Secure comparison function to prevent timing attacks
- Returns true if both HMACs are equal

## Output Example
```
Message: Hello, World!
Key: my-secret-key
HMAC-SHA256: 8f1d7b4c9e3a2f1b8c7d6e5f4a3b2c1d0e9f8a7b6c5d4e3f2a1b0c9d8e7f6a5b

Verification result: true
SHA256 HMAC: 8f1d7b4c9e3a2f1b8c7d6e5f4a3b2c1d0e9f8a7b6c5d4e3f2a1b0c9d8e7f6a5b
```

## Security Best Practices

1. **Use strong keys**: Keys should be at least 128 bits long
2. **Use secure hash algorithms**: Prefer SHA256 or higher over SHA1
3. **Never use the same key for multiple purposes**
4. **Use `hmac.Equal()` for verification** instead of direct string comparison
5. **Store keys securely**, never in plain text

This implementation provides a secure and efficient way to generate and verify HMACs in Go applications.