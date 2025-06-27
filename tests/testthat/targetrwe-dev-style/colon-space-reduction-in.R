# Test cases for `targetrwe_remove_space_around_colons` function
#
# Should reduce 2+ spaces around :, ::, and ::: to 1 space, but preserve 0 or 1
# spaces

# Case 1: Single colon (:) - no spaces (should remain unchanged)
1:10
x:y
list(a:b)

# Case 2: Single colon (:) - one space (should remain unchanged)
1 : 10
x : y
list(a : b)

# Case 3: Single colon (:) - two spaces (should be reduced to 1)
1  :  10
x  :  y
list(a  :  b)
x   :  y
x  :   y

# Case 4: Single colon (:) - three or more spaces (should be reduced to 1)
1   :   10
x    :    y
list(a     :     b)
x     : y
x  :    y

# Case 5: Double colon (::) - no spaces (should remain unchanged)
base::mean
pkg::some_function
utils::data

# Case 6: Double colon (::) - one space (should remain unchanged)
base :: mean
pkg :: calculate
utils :: data

# Case 7: Double colon (::) - two spaces (should be reduced to 1)
base  ::  mean
pkg  ::  calculate
utils  ::  data
base   :: mean
base ::  calculate

# Case 8: Double colon (::) - three or more spaces (should be reduced to 1)
base   :::   mean
pkg    :::    calculate
utils     :::     data
base    :: mean
base ::   calculate

# Case 9: Triple colon (:::) - no spaces (should remain unchanged)
base:::mean
pkg:::calculate
utils:::data

# Case 10: Triple colon (:::) - one space (should remain unchanged)
base ::: mean
pkg ::: calculate
utils ::: data

# Case 11: Triple colon (:::) - two spaces (should be reduced to 1)
base  :::  mean
pkg  :::  calculate
utils  :::  data
base   ::: mean
base :::  calculate

# Case 12: Triple colon (:::) - three or more spaces (should be reduced to 1)
base   :::   mean
pkg    :::    calculate
utils     :::     data
base     ::: mean
base :::    data

# Case 13: Mixed contexts
for (i in 1:10) print(i)
for (i in 1  :  10) print(i)
for (i in 1   :   10) print(i)
for (i in 1   : 10) print(i)

# Case 14: Complex expressions with colons
result <- package::calculate(x  :  y, data  ::  frame)
result <- package   :::   internal_function(a   :   b)
result <- package  :: calculate(x   : y)
result <- package ::: internal_function(a  :   b)
