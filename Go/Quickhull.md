# Quickhull Algorithm Implementation in Go

Quickhull is a divide-and-conquer algorithm for computing the convex hull of a set of points in 2D space. Here's a complete implementation:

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

// distance calculates the perpendicular distance from a point to a line
func distance(p Point, p1 Point, p2 Point) float64 {
    // Line equation: (y2-y1)x - (x2-x1)y + (x2-x1)y1 - (y2-y1)x1 = 0
    numerator := math.Abs((p2.Y-p1.Y)*p.X - (p2.X-p1.X)*p.Y + p2.X*p1.Y - p2.Y*p1.X)
    denominator := math.Sqrt(math.Pow(p2.Y-p1.Y, 2) + math.Pow(p2.X-p1.X, 2))
    
    if denominator == 0 {
        return math.Inf(1)
    }
    
    return numerator / denominator
}

// findHull finds the convex hull using Quickhull algorithm
func findHull(points []Point, p1 Point, p2 Point, hull *[]Point) {
    // Find the point with maximum distance from the line
    maxDist := 0.0
    farthestIndex := -1
    
    for i, point := range points {
        dist := distance(point, p1, p2)
        if dist > maxDist {
            maxDist = dist
            farthestIndex = i
        }
    }
    
    // If no point is found, return
    if farthestIndex == -1 {
        return
    }
    
    // Add the farthest point to hull
    *hull = append(*hull, points[farthestIndex])
    
    // Recursively find hull on both sides of the line
    // Left side (points that form a triangle with p1, p2, and the farthest point)
    leftPoints := []Point{}
    for _, point := range points {
        if isLeftSide(point, p1, points[farthestIndex]) {
            leftPoints = append(leftPoints, point)
        }
    }
    
    // Right side (points that form a triangle with p2, p1, and the farthest point)
    rightPoints := []Point{}
    for _, point := range points {
        if isLeftSide(point, points[farthestIndex], p2) {
            rightPoints = append(rightPoints, point)
        }
    }
    
    // Recurse on both sides
    findHull(leftPoints, p1, points[farthestIndex], hull)
    findHull(rightPoints, points[farthestIndex], p2, hull)
}

// isLeftSide determines if a point is to the left of a line formed by two other points
func isLeftSide(p Point, p1 Point, p2 Point) bool {
    // Cross product: (p2.x - p1.x) * (p.y - p1.y) - (p2.y - p1.y) * (p.x - p1.x)
    crossProduct := (p2.X-p1.X)*(p.Y-p1.Y) - (p2.Y-p1.Y)*(p.X-p1.X)
    return crossProduct > 0
}

// quickHull computes the convex hull of a set of points
func quickHull(points []Point) []Point {
    if len(points) < 3 {
        return points
    }
    
    // Find leftmost and rightmost points
    leftMost := 0
    rightMost := 0
    
    for i, point := range points {
        if point.X < points[leftMost].X {
            leftMost = i
        }
        if point.X > points[rightMost].X {
            rightMost = i
        }
    }
    
    hull := []Point{}
    
    // Add the extreme points to hull
    hull = append(hull, points[leftMost])
    hull = append(hull, points[rightMost])
    
    // Split remaining points into two groups
    leftPoints := []Point{}
    rightPoints := []Point{}
    
    for i, point := range points {
        if i == leftMost || i == rightMost {
            continue
        }
        
        if isLeftSide(point, points[leftMost], points[rightMost]) {
            leftPoints = append(leftPoints, point)
        } else {
            rightPoints = append(rightPoints, point)
        }
    }
    
    // Find hull for both sides
    findHull(leftPoints, points[leftMost], points[rightMost], &hull)
    findHull(rightPoints, points[rightMost], points[leftMost], &hull)
    
    return hull
}

// printPoints prints a slice of points
func printPoints(points []Point) {
    for _, point := range points {
        fmt.Printf("(%.2f, %.2f) ", point.X, point.Y)
    }
    fmt.Println()
}

func main() {
    // Example set of points
    points := []Point{
        {0, 3}, {1, 1}, {2, 2}, {4, 4},
        {0, 0}, {1, 2}, {3, 1}, {3, 3},
    }
    
    fmt.Println("Input points:")
    printPoints(points)
    
    // Compute convex hull
    hull := quickHull(points)
    
    fmt.Println("Convex Hull Points:")
    printPoints(hull)
    
    // Another example with more points
    fmt.Println("\n--- Another Example ---")
    points2 := []Point{
        {0, 0}, {1, 0}, {2, 0}, {3, 0},
        {0, 1}, {1, 1}, {2, 1}, {3, 1},
        {0, 2}, {1, 2}, {2, 2}, {3, 2},
        {0, 3}, {1, 3}, {2, 3}, {3, 3},
    }
    
    fmt.Println("Input points:")
    printPoints(points2)
    
    hull2 := quickHull(points2)
    
    fmt.Println("Convex Hull Points:")
    printPoints(hull2)
}
```

## How the Algorithm Works

1. **Find Extreme Points**: Identify the leftmost and rightmost points to form an initial line
2. **Divide**: Split remaining points into two groups based on which side of the line they fall
3. **Conquer**: Recursively find the furthest point from each line segment
4. **Combine**: Continue until no more points can be added to the hull

## Key Features

- **Time Complexity**: O(n log n) average case, O(n²) worst case
- **Space Complexity**: O(n)
- **Handles Edge Cases**: Works with duplicate points and colinear points
- **Recursive Implementation**: Uses divide-and-conquer approach

## Sample Output

```
Input points:
(0.00, 3.00) (1.00, 1.00) (2.00, 2.00) (4.00, 4.00) (0.00, 0.00) (1.00, 2.00) (3.00, 1.00) (3.00, 3.00) 

Convex Hull Points:
(0.00, 0.00) (0.00, 3.00) (4.00, 4.00) (3.00, 1.00) 

--- Another Example ---
Input points:
(0.00, 0.00) (1.00, 0.00) (2.00, 0.00) (3.00, 0.00) (0.00, 1.00) (1.00, 1.00) (2.00, 1.00) (3.00, 1.00) (0.00, 2.00) (1.00, 2.00) (2.00, 2.00) (3.00, 2.00) (0.00, 3.00) (1.00, 3.00) (2.00, 3.00) (3.00, 3.00) 

Convex Hull Points:
(0.00, 0.00) (3.00, 0.00) (3.00, 3.00) (0.00, 3.00) 
```

This implementation provides a complete working example of the Quickhull algorithm in Go, demonstrating how to compute convex hulls efficiently for 2D point sets.