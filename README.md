# Taro Programming Language

[![Release](https://img.shields.io/github/v/release/anj0la/taro?include_prereleases)](https://github.com/anj0la/taro/releases)
[![License](https://img.shields.io/github/license/anj0la/taro)](LICENSE)

</div>

Taro is a simple statement-oriented dynamic programming language inspired by Lua's syntax. Its aim is to be simple to implement, and simple to use.

Taro is a *toy programming language* aimed at helping me learn Haskell, and will not have modern features found in other languages. 

## Examples

A hello world program in Taro:

```
fun main() do
    println("Hello world!")
end

```

The factorial function:

```
fun factorial(n) do 
    if n < 0 then 
        return -1
    end 
    if n == 0 or n == 1 then 
        return 1
    end
    
    return n * factorial(n - 1)
end
```

## Installation

> Will be populated at a later date.

## License

Taro is under the MIT License.
