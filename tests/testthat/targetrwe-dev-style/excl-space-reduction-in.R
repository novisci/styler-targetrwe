# Test cases for targetrwe_remove_space_after_excl function
# Should reduce 2+ spaces after ! to 1 space, but preserve 0 or 1 spaces

# Case 1: No space after ! (should remain unchanged)
!TRUE
!FALSE
!is.null(x)

# Case 2: One space after ! (should remain unchanged)
! TRUE
! FALSE
! is.null(x)

# Case 3: Two spaces after ! (should be reduced to 1)
!  TRUE
!  FALSE
!  is.null(x)

# Case 4: Three or more spaces after ! (should be reduced to 1)
!   TRUE
!    FALSE
!     is.null(x)

# Case 5: Exclamation in different contexts
if (!condition) print("test")
if (! condition) print("test")
if (!  condition) print("test")
if (!   condition) print("test")

# Case 6: Complex expressions
result <- !  (x > 5 && y < 10)
result <- !   (x > 5 && y < 10)

# Case 7: Bang-bang operator !! (rlang unquoting)
!!x
!! x
!!  x
!!   x

# Case 8: Bang-bang-bang operator !!! (rlang splice)
!!!x
!!! x
!!!  x
!!!   x

# Case 9: Bang-bang in function calls
mutate(df, col = !!name)
mutate(df, col = !! name)
mutate(df, col = !!  name)
