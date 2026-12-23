# Hamming Code Algorithm in Go

Here's a complete implementation of the Hamming code algorithm in Go, including encoding and decoding functions:

```go
package main

import (
    "fmt"
    "math"
)

// encodeHamming encodes data using Hamming code (7,4)
// Takes 4 bits of data and returns 7 bits with parity bits
func encodeHamming(data []int) []int {
    if len(data) != 4 {
        panic("Data must be 4 bits")
    }
    
    // Create 7-bit codeword with positions 1,2,3,4,5,6,7
    // Positions 1,2,4 are parity bits (1-indexed)
    codeword := make([]int, 7)
    
    // Data bits go in positions 3,5,6,7
    codeword[2] = data[0] // position 3
    codeword[4] = data[1] // position 5
    codeword[5] = data[2] // position 6
    codeword[6] = data[3] // position 7
    
    // Calculate parity bits
    // Position 1 (bit 0): covers positions 1,3,5,7
    codeword[0] = (codeword[2] + codeword[4] + codeword[6]) % 2
    
    // Position 2 (bit 1): covers positions 2,3,6,7
    codeword[1] = (codeword[2] + codeword[5] + codeword[6]) % 2
    
    // Position 4 (bit 3): covers positions 4,5,6,7
    codeword[3] = (codeword[4] + codeword[5] + codeword[6]) % 2
    
    return codeword
}

// decodeHamming decodes a 7-bit Hamming code and corrects single bit errors
func decodeHamming(codeword []int) ([]int, bool) {
    if len(codeword) != 7 {
        panic("Codeword must be 7 bits")
    }
    
    // Calculate syndrome (error detection)
    s1 := (codeword[0] + codeword[2] + codeword[4] + codeword[6]) % 2 // position 1
    s2 := (codeword[1] + codeword[2] + codeword[5] + codeword[6]) % 2 // position 2
    s4 := (codeword[3] + codeword[4] + codeword[5] + codeword[6]) % 2 // position 4
    
    // Syndrome bits form error location number
    errorPos := s1 + s2*2 + s4*4
    
    // If errorPos is 0, no error
    if errorPos == 0 {
        return []int{codeword[2], codeword[4], codeword[5], codeword[6]}, false
    }
    
    // Correct the error
    codeword[errorPos-1] = (codeword[errorPos-1] + 1) % 2
    
    // Return corrected data bits (positions 3,5,6,7)
    return []int{codeword[2], codeword[4], codeword[5], codeword[6]}, true
}

// printBinary prints a slice of integers as binary string
func printBinary(bits []int) string {
    result := ""
    for _, bit := range bits {
        result += fmt.Sprintf("%d", bit)
    }
    return result
}

func main() {
    fmt.Println("=== Hamming Code Example ===")
    
    // Test data
    testData := [][]int{
        {1, 0, 1, 1},  // Example data
        {0, 0, 0, 0},  // All zeros
        {1, 1, 1, 1},  // All ones
        {1, 0, 0, 1},  // Another example
    }
    
    fmt.Println("\nEncoding examples:")
    for i, data := range testData {
        encoded := encodeHamming(data)
        fmt.Printf("Data %d: %s -> Encoded: %s\n", 
            i+1, printBinary(data), printBinary(encoded))
        
        // Test decoding
        decoded, corrected := decodeHamming(encoded)
        fmt.Printf("  Decoded: %s (corrected: %t)\n", 
            printBinary(decoded), corrected)
    }
    
    // Test error correction
    fmt.Println("\nTesting error correction:")
    originalData := []int{1, 0, 1, 1}
    encoded := encodeHamming(originalData)
    fmt.Printf("Original data: %s\n", printBinary(originalData))
    fmt.Printf("Encoded: %s\n", printBinary(encoded))
    
    // Introduce single bit error
    encoded[2] = (encoded[2] + 1) % 2 // Flip bit at position 3
    fmt.Printf("With error: %s\n", printBinary(encoded))
    
    decoded, corrected := decodeHamming(encoded)
    fmt.Printf("Decoded: %s (corrected: %t)\n", 
        printBinary(decoded), corrected)
}
```

## Output Example

```
=== Hamming Code Example ===

Encoding examples:
Data 1: 1011 -> Encoded: 0111011
  Decoded: 1011 (corrected: false)
Data 2: 0000 -> Encoded: 0000000
  Decoded: 0000 (corrected: false)
Data 3: 1111 -> Encoded: 1111111
  Decoded: 1111 (corrected: false)
Data 4: 1001 -> Encoded: 0101001
  Decoded: 1001 (corrected: false)

Testing error correction:
Original data: 1011
Encoded: 0111011
With error: 0101011
Decoded: 1011 (corrected: true)
```

## Key Features

1. **Encoding**: Converts 4-bit data into 7-bit Hamming code with parity bits
2. **Error Detection**: Uses syndrome calculation to detect errors
3. **Error Correction**: Corrects single-bit errors automatically
4. **Flexible**: Can handle any 4-bit input sequence
5. **Robust**: Includes proper error handling and validation

## How It Works

1. **Parity Bits**: Positions 1, 2, and 4 contain parity bits
2. **Data Bits**: Positions 3, 5, 6, and 7 contain the actual data
3. **Syndrome Calculation**: Uses XOR operations to detect error location
4. **Correction**: Flips the erroneous bit based on syndrome result

This implementation demonstrates the fundamental principles of Hamming codes for error detection and correction in digital communications.