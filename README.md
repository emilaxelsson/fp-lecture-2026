# FP lecture 2026

A simple task manager for the purpose of demonstrating "worry-free programming with types".

The back end is implemented in Haskell and consists of three layers:

  * The *API layer*, which defines the HTTP API and handles requests
  * The *logic layer*, which defines the core data types and business logic
  * The *persistence layer*, which handles database interactions

Using separate layers gives modularity and freedom, but also means that each new feature requires changes in multiple places. However, the use of dedicated types in each layer means that the compiler can guide you through the necessary changes.

One example of a new feature is on the `meetings` branch. This feature was implemented using the following simple process:

  1. Extend the API with a new request
  2. Fix type errors and warnings from the compiler
  3. Repeat step 2 until no problems remain
