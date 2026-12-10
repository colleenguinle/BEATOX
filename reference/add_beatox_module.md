# Add a module to the BEATOX application

Add a module to the BEATOX application

## Usage

``` r
add_beatox_module(modules, module, after = NULL)
```

## Arguments

- modules:

  List of modules (e.g.,
  [`beatox_modules()`](https://colleenguinle.github.io/BEATOX/reference/beatox_modules.md)).

- module:

  Module created with
  [`beatox_module()`](https://colleenguinle.github.io/BEATOX/reference/beatox_module.md).

- after:

  Identifier of the module after which the new module is placed in the
  sidebar (`NULL`: at the end, after the IBR-T module).

## Value

The list of modules with the new module.

## See also

[`beatox_module()`](https://colleenguinle.github.io/BEATOX/reference/beatox_module.md)
for an example.
