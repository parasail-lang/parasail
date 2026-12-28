procedure Errors is
   --  Each line with a comment has an error in an aspect specification
   type Count is range 0 .. 100 with Size => 32, Size => 32;     --  twice
   type Ratio is digits 6 with Default_Value;                    --  no value
   type Row is array (1 .. 3) of Integer with Pre => True;       --  a type
   A : Integer := 1 with Inline;                                 --  an object
   B : Integer renames A with Volatile;                          --  a renaming
   type Point is record
      X : Integer with Pack;                                     --  a component
   end record with Pack;

   procedure Nothing with Pre => A > 0 is null;                  --  its place
   function Next (N : Integer) return Integer
     with Pre => N > 0 is (N + 1);                               --  its place
   procedure Show (N : Integer with Atomic) is null;             --  a parameter

   package Inner with Pack is                                    --  a package
      procedure Stop;
   end Inner;
   package body Inner with Pure is                               --  a body
      procedure Stop is null;
   end Inner;

   generic
      type Item is private with Pack;                            --  a formal
      with procedure Action with Inline;
   procedure Do_It;
   procedure Do_It is
   begin
      Action;
   end Do_It;

   task Worker with Inline;                                      --  a task
   task body Worker is
   begin
      null;
   end Worker;

   package Shapes is
      type Shape is tagged null record;
      procedure Draw (S : Shape; N : Integer)
        with Pre => N > 0, Pre'Class => N > 1;                   --  fine
      procedure Move (S : Shape; N : Integer)
        with Pre'Class => N > 0, Pre'Class => N > 1;             --  twice
      procedure Hide (S : Shape) with Inline'Class;              --  no 'Class
   end Shapes;
   package body Shapes is
      procedure Draw (S : Shape; N : Integer) is null;
      procedure Move (S : Shape; N : Integer) is null;
      procedure Hide (S : Shape) is null;
   end Shapes;

   type Flags is array (1 .. 8) of Boolean with Pack, Component_Size => 1;
begin
   null;
end Errors;
