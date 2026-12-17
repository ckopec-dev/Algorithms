# Bloom Filter Implementation in Go

A Bloom filter is a probabilistic data structure that tests whether an element is a member of a set. It can tell you if an element is definitely not in the set or possibly in the set (with some probability of false positives).

## Code Implementation

```go
package main

import (
    "fmt"
    "hash/fnv"
)

// BloomFilter represents a Bloom filter
type BloomFilter struct {
    bitArray []bool
    k        int // number of hash functions
    m        int // size of bit array
}

// NewBloomFilter creates a new Bloom filter with given capacity and error rate
func NewBloomFilter(capacity int, errorRate float64) *BloomFilter {
    // Calculate optimal values for m (bit array size) and k (number of hash functions)
    m := int(float64(capacity) * -1.44 * 1.44 / (errorRate * math.Log(errorRate)))
    k := int(0.693 * float64(m) / float64(capacity))
    
    return &BloomFilter{
        bitArray: make([]bool, m),
        k:        k,
        m:        m,
    }
}

// hash calculates a hash value for a given string
func (bf *BloomFilter) hash(s string, seed uint32) uint32 {
    h := fnv.New32a()
    h.Write([]byte(s))
    return h.Sum32() + seed
}

// add adds an element to the Bloom filter
func (bf *BloomFilter) Add(s string) {
    for i := 0; i < bf.k; i++ {
        hashValue := bf.hash(s, uint32(i))
        index := hashValue % uint32(bf.m)
        bf.bitArray[index] = true
    }
}

// contains checks if an element might be in the set
func (bf *BloomFilter) Contains(s string) bool {
    for i := 0; i < bf.k; i++ {
        hashValue := bf.hash(s, uint32(i))
        index := hashValue % uint32(bf.m)
        if !bf.bitArray[index] {
            return false
        }
    }
    return true
}

// Example usage
func main() {
    // Create a Bloom filter for 1000 elements with 1% error rate
    bf := NewBloomFilter(1000, 0.01)
    
    // Add some elements
    words := []string{"apple", "banana", "cherry", "date", "elderberry"}
    for _, word := range words {
        bf.Add(word)
        fmt.Printf("Added: %s\n", word)
    }
    
    // Test membership
    testWords := []string{"apple", "grape", "banana", "kiwi", "cherry"}
    fmt.Println("\nMembership testing:")
    for _, word := range testWords {
        if bf.Contains(word) {
            fmt.Printf("%s: Possibly in set\n", word)
        } else {
            fmt.Printf("%s: Definitely not in set\n", word)
        }
    }
}
```

## Enhanced Version with Better Error Handling

```go
package main

import (
    "fmt"
    "hash/fnv"
    "math"
)

// BloomFilter represents a Bloom filter data structure
type BloomFilter struct {
    bitArray []bool
    k        int // number of hash functions
    m        int // size of bit array
}

// NewBloomFilter creates a new Bloom filter with specified capacity and error rate
func NewBloomFilter(capacity int, errorRate float64) *BloomFilter {
    if capacity <= 0 || errorRate <= 0 || errorRate >= 1 {
        panic("Invalid parameters for BloomFilter")
    }
    
    // Calculate optimal bit array size (m)
    m := int(float64(capacity) * math.Log(1/errorRate) / (math.Ln2 * math.Ln2))
    
    // Calculate optimal number of hash functions (k)
    k := int(math.Ceil(float64(m) * math.Ln2 / float64(capacity)))
    
    return &BloomFilter{
        bitArray: make([]bool, m),
        k:        k,
        m:        m,
    }
}

// hash calculates a hash value using FNV-1a algorithm
func (bf *BloomFilter) hash(s string, seed uint32) uint32 {
    h := fnv.New32a()
    h.Write([]byte(s))
    return h.Sum32() + seed
}

// Add inserts an element into the Bloom filter
func (bf *BloomFilter) Add(s string) {
    for i := 0; i < bf.k; i++ {
        hashValue := bf.hash(s, uint32(i))
        index := hashValue % uint32(bf.m)
        bf.bitArray[index] = true
    }
}

// Contains checks if an element might be in the set
func (bf *BloomFilter) Contains(s string) bool {
    for i := 0; i < bf.k; i++ {
        hashValue := bf.hash(s, uint32(i))
        index := hashValue % uint32(bf.m)
        if !bf.bitArray[index] {
            return false
        }
    }
    return true
}

// Size returns the size of the Bloom filter
func (bf *BloomFilter) Size() int {
    return bf.m
}

// HashCount returns the number of hash functions used
func (bf *BloomFilter) HashCount() int {
    return bf.k
}

// Example usage with demonstration
func main() {
    fmt.Println("Bloom Filter Demo")
    fmt.Println("=================")
    
    // Create Bloom filter for 100 elements with 5% error rate
    bf := NewBloomFilter(100, 0.05)
    
    fmt.Printf("Bloom Filter created with:\n")
    fmt.Printf("- Size: %d bits\n", bf.Size())
    fmt.Printf("- Hash functions: %d\n", bf.HashCount())
    
    // Add some elements
    fruits := []string{"apple", "banana", "cherry", "date", "elderberry", "fig", "grape"}
    fmt.Println("\nAdding fruits to Bloom filter:")
    for _, fruit := range fruits {
        bf.Add(fruit)
        fmt.Printf("  Added: %s\n", fruit)
    }
    
    // Test various elements
    fmt.Println("\nMembership testing:")
    testItems := []string{"apple", "grape", "banana", "kiwi", "cherry", "orange", "date"}
    
    for _, item := range testItems {
        if bf.Contains(item) {
            fmt.Printf("  %s: Possibly in set (could be false positive)\n", item)
        } else {
            fmt.Printf("  %s: Definitely not in set\n", item)
        }
    }
}
```

## Key Features

1. **Probabilistic**: Can return false positives but never false negatives
2. **Space Efficient**: Uses minimal memory compared to storing actual elements
3. **Fast Operations**: Add and lookup are O(k) where k is the number of hash functions
4. **No Deletion**: Standard Bloom filters don't support element removal (though variants exist)

## Time Complexity
- **Add**: O(k) where k is the number of hash functions
- **Contains**: O(k) where k is the number of hash functions

## Space Complexity
- O(m) where m is the size of the bit array

The Bloom filter is commonly used in databases, web crawlers, and network applications where you need to quickly check if an item has been seen before with minimal memory usage.