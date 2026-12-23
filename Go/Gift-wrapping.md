# Gift Wrapping Algorithm (Jarvis March) in Go

The gift wrapping algorithm is a simple method for computing the convex hull of a set of points in 2D space.

```go
package main

import (
    "fmt"
    "math"
)

// Point represents a 2D point
type Point struct {
    X, Y float64
}

// crossProduct calculates the cross product of three points
// Returns positive value if counter-clockwise turn, negative for clockwise
func crossProduct(p1, p2, p3 Point) float64 {
    return (p2.X-p1.X)*(p3.Y-p1.Y) - (p2.Y-p1.Y)*(p3.X-p1.X)
}

// distance calculates the Euclidean distance between two points
func distance(p1, p2 Point) float64 {
    return math.Sqrt(math.Pow(p2.X-p1.X, 2) + math.Pow(p2.Y-p1.Y, 2))
}

// findLeftmostPoint finds the point with the smallest x-coordinate
func findLeftmostPoint(points []Point) Point {
    leftmost := points[0]
    for _, p := range points {
        if p.X < leftmost.X {
            leftmost = p
        }
    }
    return leftmost
}

// giftWrapping finds the convex hull using the Jarvis march algorithm
func giftWrapping(points []Point) []Point {
    if len(points) < 3 {
        return points
    }
    
    // Find the leftmost point
    start := findLeftmostPoint(points)
    
    hull := make([]Point, 0)
    current := start
    
    for {
        hull = append(hull, current)
        
        // Find the next point that makes the largest counter-clockwise turn
        next := points[0]
        for _, p := range points {
            if p == current {
                continue
            }
            
            // If we haven't found a valid next point yet, or if this point
            // makes a larger counter-clockwise turn than the current next point
            cp := crossProduct(current, next, p)
            if next == current || cp > 0 || (cp == 0 && distance(current, p) > distance(current, next)) {
                next = p
            }
        }
        
        current = next
        
        // Stop when we return to the starting point
        if current == start {
            break
        }
    }
    
    return hull
}

func main() {
    // Example set of points
    points := []Point{
        {0, 3}, {1, 1}, {2, 2}, {4, 4},
        {0, 0}, {1, 2}, {3, 1}, {3, 3},
    }
    
    fmt.Println("Input points:")
    for i, p := range points {
        fmt.Printf("  %d: (%.1f, %.1f)\n", i+1, p.X, p.Y)
    }
    
    // Find convex hull
    hull := giftWrapping(points)
    
    fmt.Println("\nConvex Hull Points:")
    for i, p := range hull {
        fmt.Printf("  %d: (%.1f, %.1f)\n", i+1, p.X, p.Y)
    }
    
    fmt.Printf("\nTotal points in convex hull: %d\n", len(hull))
}
```

## How it works:

1. **Find the starting point**: The leftmost point (smallest x-coordinate) is chosen as the starting point
2. **Iteratively build the hull**: 
   - From the current point, find the next point that makes the largest counter-clockwise turn
   - This is determined using the cross product of three consecutive points
3. **Continue until returning to start**: The algorithm stops when it returns to the initial point

## Key components:

- **crossProduct function**: Determines the orientation of three points (clockwise, counter-clockwise, or collinear)
- **findLeftmostPoint function**: Identifies the starting point for the algorithm
- **giftWrapping function**: Implements the main algorithm logic

## Time Complexity:
- **Worst case**: O(n²) where n is the number of points
- **Best case**: O(nh) where h is the number of points on the hull

## Space Complexity:
- O(h) for storing the convex hull points

The algorithm is simple to understand and implement, making it a good choice for educational purposes or when dealing with small datasets.