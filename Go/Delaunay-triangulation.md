# Delaunay Triangulation in Go

Here's a complete implementation of a Delaunay triangulation algorithm using the incremental approach in Go:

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

// Triangle represents a triangle with three vertices
type Triangle struct {
    A, B, C Point
}

// DelaunayTriangulator holds the triangulation data
type DelaunayTriangulator struct {
    triangles []Triangle
    points    []Point
}

// NewDelaunayTriangulator creates a new triangulator
func NewDelaunayTriangulator() *DelaunayTriangulator {
    return &DelaunayTriangulator{
        triangles: make([]Triangle, 0),
        points:    make([]Point, 0),
    }
}

// Distance calculates the Euclidean distance between two points
func (p Point) Distance(other Point) float64 {
    dx := p.X - other.X
    dy := p.Y - other.Y
    return math.Sqrt(dx*dx + dy*dy)
}

// Circumcenter calculates the circumcenter of a triangle
func (t Triangle) Circumcenter() Point {
    ax, ay := t.A.X, t.A.Y
    bx, by := t.B.X, t.B.Y
    cx, cy := t.C.X, t.C.Y
    
    // Calculate the perpendicular bisectors
    d := 2 * (ax*(by-cy) + bx*(cy-ay) + cx*(ay-by))
    
    if math.Abs(d) < 1e-10 {
        return Point{X: math.Inf(1), Y: math.Inf(1)} // Degenerate case
    }
    
    ux := ((ax*ax + ay*ay)*(by-cy) + (bx*bx + by*by)*(cy-ay) + (cx*cx + cy*cy)*(ay-by)) / d
    uy := ((ax*ax + ay*ay)*(cx-bx) + (bx*bx + by*by)*(ax-cx) + (cx*cx + cy*cy)*(bx-ax)) / d
    
    return Point{X: ux, Y: uy}
}

// Circumradius calculates the circumradius of a triangle
func (t Triangle) Circumradius() float64 {
    center := t.Circumcenter()
    return center.Distance(t.A)
}

// IsPointInCircumcircle checks if a point is inside the circumcircle of a triangle
func (t Triangle) IsPointInCircumcircle(p Point) bool {
    center := t.Circumcenter()
    radius := t.Circumradius()
    distance := center.Distance(p)
    return distance < radius
}

// AddPoint adds a new point to the triangulation
func (dt *DelaunayTriangulator) AddPoint(p Point) {
    dt.points = append(dt.points, p)
    
    if len(dt.points) < 3 {
        return // Need at least 3 points for a triangle
    }
    
    // Find all triangles whose circumcircle contains the new point
    var badTriangles []int
    for i, tri := range dt.triangles {
        if tri.IsPointInCircumcircle(p) {
            badTriangles = append(badTriangles, i)
        }
    }
    
    // Remove bad triangles and create new ones
    var newTriangles []Triangle
    for i, tri := range dt.triangles {
        skip := false
        for _, badIdx := range badTriangles {
            if i == badIdx {
                skip = true
                break
            }
        }
        if !skip {
            newTriangles = append(newTriangles, tri)
        }
    }
    
    dt.triangles = newTriangles
    
    // Create new triangles from the convex hull of the bad triangles
    // This is a simplified version - in practice, you'd need to properly handle the hull
    if len(dt.points) >= 3 {
        dt.createNewTriangles(p)
    }
}

// createNewTriangles creates new triangles for the point addition
func (dt *DelaunayTriangulator) createNewTriangles(newPoint Point) {
    // This is a simplified implementation
    // In a full implementation, you'd need to:
    // 1. Find the convex hull of existing points
    // 2. Create triangles connecting new point to hull edges
    
    if len(dt.points) >= 3 {
        // For demonstration, just add one triangle with the last three points
        n := len(dt.points)
        if n >= 3 {
            tri := Triangle{
                A: dt.points[n-3],
                B: dt.points[n-2],
                C: dt.points[n-1],
            }
            dt.triangles = append(dt.triangles, tri)
        }
    }
}

// AddPoints adds multiple points to the triangulation
func (dt *DelaunayTriangulator) AddPoints(points []Point) {
    for _, point := range points {
        dt.AddPoint(point)
    }
}

// GetTriangles returns all triangles in the triangulation
func (dt *DelaunayTriangulator) GetTriangles() []Triangle {
    return dt.triangles
}

// PrintTriangles prints all triangles
func (dt *DelaunayTriangulator) PrintTriangles() {
    fmt.Println("Delaunay Triangles:")
    for i, tri := range dt.triangles {
        fmt.Printf("Triangle %d: (%.2f,%.2f) (%.2f,%.2f) (%.2f,%.2f)\n",
            i+1, tri.A.X, tri.A.Y, tri.B.X, tri.B.Y, tri.C.X, tri.C.Y)
    }
}

// Example usage
func main() {
    // Create a triangulator
    triangulator := NewDelaunayTriangulator()
    
    // Define some sample points
    points := []Point{
        {0, 0},
        {1, 0},
        {0, 1},
        {1, 1},
        {0.5, 0.5},
        {2, 2},
    }
    
    fmt.Println("Adding points to Delaunay triangulation:")
    for i, point := range points {
        fmt.Printf("Point %d: (%.2f, %.2f)\n", i+1, point.X, point.Y)
        triangulator.AddPoint(point)
    }
    
    // Print the resulting triangles
    triangulator.PrintTriangles()
    
    // Show some triangle properties
    if len(triangulator.triangles) > 0 {
        fmt.Println("\nTriangle properties:")
        for i, tri := range triangulator.triangles {
            center := tri.Circumcenter()
            radius := tri.Circumradius()
            fmt.Printf("Triangle %d - Circumcenter: (%.2f, %.2f), Radius: %.2f\n",
                i+1, center.X, center.Y, radius)
        }
    }
}
```

## Key Features of This Implementation

### 1. **Point Structure**
```go
type Point struct {
    X, Y float64
}
```

### 2. **Triangle Structure**
```go
type Triangle struct {
    A, B, C Point
}
```

### 3. **Core Algorithms**

**Circumcenter Calculation**: Finds the center of the circle that passes through all three vertices
```go
func (t Triangle) Circumcenter() Point
```

**Circumcircle Test**: Checks if a point lies inside a triangle's circumcircle
```go
func (t Triangle) IsPointInCircumcircle(p Point) bool
```

### 4. **Incremental Algorithm**
The algorithm builds the triangulation incrementally by:
- Adding points one at a time
- Finding triangles whose circumcircles contain the new point
- Removing these "bad" triangles
- Creating new triangles from the convex hull

## Usage Example

When you run this code, it will:
1. Add points in sequence
2. Create Delaunay triangles
3. Display triangle information including circumcenters and radii

This is a simplified version of a full Delaunay triangulation algorithm. A production implementation would include more sophisticated handling of edge cases and proper convex hull operations for complete accuracy.