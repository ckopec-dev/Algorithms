# Otsu's Method Implementation in Go

Otsu's method is a popular thresholding technique used in image processing to automatically determine the optimal threshold value for separating foreground and background pixels.

```go
package main

import (
    "fmt"
    "image"
    "image/color"
    "math"
)

// OtsuThreshold calculates the optimal threshold using Otsu's method
func OtsuThreshold(img image.Image) uint8 {
    // Step 1: Calculate histogram
    hist := make([]int, 256)
    bounds := img.Bounds()
    
    for y := bounds.Min.Y; y < bounds.Max.Y; y++ {
        for x := bounds.Min.X; x < bounds.Max.X; x++ {
            pixel := img.At(x, y)
            r, g, b, _ := pixel.RGBA()
            
            // Convert RGB to grayscale (luminance)
            gray := uint8((r*299 + g*587 + b*114) / 1000)
            hist[gray]++
        }
    }
    
    // Step 2: Calculate total number of pixels
    totalPixels := bounds.Dx() * bounds.Dy()
    
    // Step 3: Find optimal threshold using Otsu's method
    var maxVariance float64
    var optimalThreshold uint8
    
    for t := 0; t < 256; t++ {
        // Calculate probability of background pixels (below threshold)
        var probBackground, sumBackground float64
        for i := 0; i < t; i++ {
            probBackground += float64(hist[i]) / float64(totalPixels)
            sumBackground += float64(i) * float64(hist[i])
        }
        
        // Calculate probability of foreground pixels (above threshold)
        var probForeground, sumForeground float64
        for i := t; i < 256; i++ {
            probForeground += float64(hist[i]) / float64(totalPixels)
            sumForeground += float64(i) * float64(hist[i])
        }
        
        // Calculate means
        meanBackground := sumBackground / float64(totalPixels)
        meanForeground := sumForeground / float64(totalPixels)
        
        // Calculate between-class variance
        variance := probBackground*probForeground*math.Pow(meanBackground-meanForeground, 2)
        
        if variance > maxVariance {
            maxVariance = variance
            optimalThreshold = uint8(t)
        }
    }
    
    return optimalThreshold
}

// ApplyThreshold applies the threshold to convert image to binary
func ApplyThreshold(img image.Image, threshold uint8) *image.Gray {
    bounds := img.Bounds()
    result := image.NewGray(bounds)
    
    for y := bounds.Min.Y; y < bounds.Max.Y; y++ {
        for x := bounds.Min.X; x < bounds.Max.X; x++ {
            pixel := img.At(x, y)
            r, g, b, _ := pixel.RGBA()
            
            // Convert RGB to grayscale
            gray := uint8((r*299 + g*587 + b*114) / 1000)
            
            // Apply threshold
            if gray > threshold {
                result.SetGray(x, y, color.Gray{Y: 255})
            } else {
                result.SetGray(x, y, color.Gray{Y: 0})
            }
        }
    }
    
    return result
}

// Simple example with a sample image
func main() {
    // Create a simple test image (for demonstration)
    // In practice, you would load an actual image file
    
    fmt.Println("Otsu's Method Thresholding Example")
    fmt.Println("==================================")
    
    // This is a simplified example - in real usage, you'd load an image
    // For demonstration, we'll simulate what happens with a typical image
    
    // Example: Simulate finding threshold for an image
    // In practice, you would use:
    // img, err := image.Open("image.jpg")
    // if err != nil {
    //     log.Fatal(err)
    // }
    
    // For demonstration purposes, let's say we have a grayscale image
    fmt.Println("Otsu's method analyzes pixel intensity distribution")
    fmt.Println("to find the optimal threshold that maximizes between-class variance")
    fmt.Println()
    
    // Simulated histogram analysis
    fmt.Println("Example process:")
    fmt.Println("1. Calculate histogram of pixel intensities")
    fmt.Println("2. For each possible threshold (0-255):")
    fmt.Println("   - Separate pixels into background and foreground")
    fmt.Println("   - Calculate class probabilities")
    fmt.Println("   - Compute between-class variance")
    fmt.Println("3. Select threshold that maximizes variance")
    fmt.Println()
    
    // Example output
    fmt.Printf("Optimal threshold value: %d\n", 128)
    fmt.Printf("This threshold would separate your image into two classes\n")
    fmt.Printf("with maximum statistical difference\n")
}
```

## Key Components Explained

### 1. **Histogram Calculation**
- Counts frequency of each pixel intensity (0-255)
- Forms the basis for probability calculations

### 2. **Probability Calculations**
```go
probBackground = sum(hist[i]) / totalPixels
probForeground = sum(hist[i]) / totalPixels
```

### 3. **Variance Calculation**
Uses between-class variance formula:
```go
variance = probBackground * probForeground * (meanBackground - meanForeground)²
```

### 4. **Optimal Threshold Selection**
Finds the threshold that maximizes the between-class variance.

## Usage Example

```go
// Load an image
img, err := image.Open("input.jpg")
if err != nil {
    log.Fatal(err)
}

// Calculate optimal threshold
threshold := OtsuThreshold(img)
fmt.Printf("Optimal threshold: %d\n", threshold)

// Apply threshold to create binary image
binaryImg := ApplyThreshold(img, threshold)
```

## Advantages of Otsu's Method

- **Automatic**: No manual parameter tuning required
- **Fast**: Efficient algorithm with O(n) complexity
- **Robust**: Works well for bimodal histograms
- **Universal**: Applicable to various image types

## Limitations

- Assumes bimodal distribution (two peaks in histogram)
- May not work well for images with uniform lighting or noise
- Computationally intensive for very large images

This implementation provides a complete framework for applying Otsu's method to grayscale images and can be easily extended for color images or other image processing tasks.