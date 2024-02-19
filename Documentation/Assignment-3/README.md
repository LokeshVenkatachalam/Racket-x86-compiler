# Assignment 3

## Some notes on output:

- If the output is greater than 256 or less than 0, then we **get the output mod 256**, as only upto 256 is returned in a bash shell.
- Bash return codes range is `0-255`
- If the output is `0` or `256` we get a `EOF` error.
