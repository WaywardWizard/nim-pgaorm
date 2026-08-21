## # Database Connections
## async_postgres has support for connection pooling etcetera
##
## Procedure generation can be configured to use a pool, direct connection etc.
##
## # Type Conversion, Nim to PostGres
## `module typeconversion`
## 
## # Modelling from objects
## `module modelling`
## 
## # CRUD proc generation
## `module crud`
## 
## # Public API
## `module api`
##
## # Module responsibility
## This top level module (at compiletime) deals with;
## * Converting type declarations to Model and Field and validating them
## * Assembling them into a Schema and evaluating that.
## * Generating runtime ORM procs
##

