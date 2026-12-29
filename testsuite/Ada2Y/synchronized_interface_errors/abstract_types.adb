--  Objects and functions of abstract types, 3.9.3 (8), and primitive
--  subprograms of interfaces, 3.9.4
procedure Abstract_Types is
   package P is
      type I is interface;
      procedure A (X : in out I) is abstract;
      procedure N (X : access I) is null;
      procedure C (X : I'Class);
      function F return I is abstract;
      procedure Bad1 (X : I);                     --  neither abstract nor null
      function Bad2 (X : access I) return Integer;          --  not abstract
      function Bad3 (X : I) return Boolean is (True);       --  not abstract

      type Abs_T is abstract tagged record
         X : Integer;
      end record;
      type Con is new Abs_T with null record;
      type Rec is record
         C : Abs_T;                               --  a component
      end record;
      type Ext is new Con with record
         C : I;                                   --  a component
      end record;
   end P;

   package body P is
      procedure C (X : I'Class) is null;
      procedure Bad1 (X : I) is null;
      function Bad2 (X : access I) return Integer is (1);
   end P;
   use P;

   type Ref is access Abs_T;
   type Class_Ref is access Abs_T'Class;
   type Arr is array (1 .. 2) of Abs_T;           --  a component
   type Refs is array (1 .. 2) of Ref;

   Object : Abs_T;                                --  an object
   Var    : aliased Con;
   View   : Abs_T renames Abs_T (Var);
   R1     : Class_Ref := new Con;
   R2     : Ref := new Abs_T;                     --  an allocator
   R3     : Class_Ref := new Abs_T'(X => 1);      --  an aggregate

   function G return access Abs_T'Class is (null);
   function H return access Abs_T is (null);      --  a function

   generic
      In_Out : in out Abs_T;
      In_Obj : Abs_T;                             --  a formal object
   package Gen is end Gen;
begin
   Abs_T (Var) := View;                           --  an assignment
end Abstract_Types;
