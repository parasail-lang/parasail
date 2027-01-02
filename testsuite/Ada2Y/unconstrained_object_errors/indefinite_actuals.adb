--  Indefinite subtypes and generic units
procedure Indefinite_Actuals is

   type Text (Len : Natural) is null record;
   type Texts is array (1 .. 2) of Text;
   type Names is array (1 .. 2) of String;
   type Person is record
      Name : String;
   end record;

   generic
      type T is private;
   package Definite is
      X : T;
   end Definite;

   generic
      type T (<>) is private;
      Init : T;
   package Any is
      X1 : T;                                  --  ERROR: no initial value
      X2 : T := Init;
      type Rec is record
         C1 : T;                               --  ERROR: no default
         C2 : T := Init;
      end record;
      type List is array (1 .. 2) of T;
      X3 : List;                               --  ERROR: no initial value
      type Ptr is access T;
      X4 : Ptr := new T;                       --  ERROR: no initial value
      X5 : Ptr := new T'(Init);
   end Any;

   package P1 is new Definite (Text);          --  ERROR: indefinite
   package P2 is new Definite (Texts);         --  ERROR: indefinite
   package P3 is new Definite (String);        --  ERROR: indefinite
   package P4 is new Definite (Names);
   package P5 is new Definite (Person);
begin
   null;
end Indefinite_Actuals;
