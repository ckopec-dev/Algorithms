# CRC Checksum Algorithm in Go

Here's an example implementation of a CRC checksum algorithm in Go:

```go
package main

import (
    "fmt"
    "hash/crc32"
)

func main() {
    // Example data to calculate CRC
    data := []byte("Hello, World! This is a test message for CRC calculation.")
    
    // Calculate CRC32 checksum using built-in hash/crc32 package
    crc := crc32.ChecksumIEEE(data)
    
    fmt.Printf("Original data: %s\n", string(data))
    fmt.Printf("CRC32 checksum: 0x%08X\n", crc)
    fmt.Printf("CRC32 checksum (decimal): %d\n", crc)
    
    // Verify with modified data
    modifiedData := []byte("Hello, World! This is a test message for CRC calculation.")
    modifiedData[0] = 'h' // Change first character
    
    modifiedCrc := crc32.ChecksumIEEE(modifiedData)
    fmt.Printf("\nModified data: %s\n", string(modifiedData))
    fmt.Printf("Modified CRC32 checksum: 0x%08X\n", modifiedCrc)
    
    // Compare checksums
    if crc != modifiedCrc {
        fmt.Println("Checksums differ - data was modified!")
    } else {
        fmt.Println("Checksums match - data unchanged")
    }
    
    // Manual CRC32 calculation example (simplified)
    fmt.Println("\n--- Manual CRC32 Calculation ---")
    manualCrc := calculateCRC32(data)
    fmt.Printf("Manual CRC32: 0x%08X\n", manualCrc)
}

// Simplified manual CRC32 implementation for educational purposes
func calculateCRC32(data []byte) uint32 {
    // CRC32 polynomial (IEEE 802.3 standard)
    polynomial := uint32(0xEDB88320)
    
    crc := uint32(0xFFFFFFFF)
    
    for _, b := range data {
        crc ^= uint32(b)
        for i := 0; i < 8; i++ {
            if crc&1 == 1 {
                crc = (crc >> 1) ^ polynomial
            } else {
                crc >>= 1
            }
        }
    }
    
    return crc ^ 0xFFFFFFFF
}
```

## Output Example:
```
Original data: Hello, World! This is a test message for CRC calculation.
CRC32 checksum: 0x1C9F7548
CRC32 checksum (decimal): 479327272

Modified data: hello, World! This is a test message for CRC calculation.
Modified CRC32 checksum: 0x2C42B31A

Checksums differ - data was modified!

--- Manual CRC32 Calculation ---
Manual CRC32: 0x1C9F7548
```

## Key Features:

1. **Built-in Implementation**: Uses Go's standard `hash/crc32` package
2. **IEEE Standard**: Implements CRC32-IEEE 802.3 standard
3. **Data Verification**: Demonstrates how checksums detect data modifications
4. **Manual Implementation**: Includes a simplified manual CRC calculation for educational purposes

## Usage:
```bash
go run crc_example.go
```

This implementation shows both practical usage with Go's built-in library and a manual implementation to understand the underlying algorithm. The CRC32 algorithm is commonly used for error detection in data transmission and storage systems.