# Test cases for unary plus/minus spacing
# Unary operators preserve 0-1 spaces, 2+ spaces reduced to 1

# Case 1: Unary minus with no space (should remain unchanged)
-x
-5
-c("a", "b")

# Case 2: Unary minus with one space (should remain unchanged)
- x
- 5
- c("a", "b")

# Case 3: Unary minus with two+ spaces (reduced to 1)
-  x
-   5
-    c("a", "b")

# Case 4: Unary plus with various spacing
+x
+ x
+  x

# Case 5: In expressions
y <- -x
y <- - x
y <- -  x
