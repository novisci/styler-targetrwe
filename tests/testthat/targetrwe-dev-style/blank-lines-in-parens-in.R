# Blank line after ( is preserved
ccw_protocols(

  ccw_protocol(arg = 1)
)

# Multiple blank lines reduced to one
another_call(



  value = 42
)

# Blank line before ) is removed
closing_test(
  x = 1

)

# Nested calls
outer(

  inner(

    value
  )
)

# Square brackets - blank line preserved
my_list[

  1
]

# Square brackets - multiple blank lines reduced to one
my_list[



  2
]

# Double square brackets - blank line preserved
my_list[[

  "key"
]]

# Double square brackets - multiple blank lines reduced to one
my_list[[



  "other"
]]

# Nested with multiple blank lines in inner call
outer(

  inner(



    value
  )
)

# No blank line stays unchanged
simple_call(
  x = 1
)
