package Initialization_0 is

   function Func return Integer;

   type Scalar is new Integer
     with Preelaborable_Initialization;  -- ERROR:
   type Acc is access Integer
     with Preelaborable_Initialization;  -- ERROR:
   type Rec is record
      X : Integer;
   end record
     with Preelaborable_Initialization;  -- OK.
   type Rec_Call is record
      X : Integer := Func;
   end record
     with Preelaborable_Initialization;  -- ERROR:

   type Full_Call is private
     with Preelaborable_Initialization;  -- ERROR:
   type Full_Call_OK is private
     with Preelaborable_Initialization => False;                    -- OK.
   type Full_Private is private
     with Preelaborable_Initialization;  -- ERROR:
   type Full_Scalar is private
     with Preelaborable_Initialization;  -- OK.

   protected type Prot_Entry
     with Preelaborable_Initialization   -- ERROR:
   is
      entry E;
   end Prot_Entry;

   protected type Prot_Call
     with Preelaborable_Initialization   -- ERROR:
   is
      procedure P;
   private
      X : Integer := Func;
   end Prot_Call;

   type Has_None is private;

   B1 : constant Boolean := Scalar'Preelaborable_Initialization;    -- ERROR:
   B2 : constant Boolean := Has_None'Preelaborable_Initialization;  -- OK.

private
   type Full_Call is new Rec_Call;
   type Full_Call_OK is new Rec_Call;
   type Has_None is null record;
   type Inner is record
      X : Full_Call_OK;
   end record;
   type Full_Private is new Inner;
   type Full_Scalar is new Integer;
end Initialization_0;

with Initialization_0;
generic
   type T is private with Preelaborable_Initialization;             -- OK.
   type U is private;                    -- OK.
   type D is new Initialization_0.Has_None
     with Preelaborable_Initialization;  -- OK.
package Initialization_1 is
   type V is private
     with Preelaborable_Initialization =>                           -- OK.
       T'Preelaborable_Initialization
         and U'Preelaborable_Initialization;
private
   type V is record
      X : T;
      Y : U;
   end record;
end Initialization_1;

generic
   type T is (<>) with Preelaborable_Initialization;                -- ERROR:
package Initialization_2 is
end Initialization_2;

generic
   type T is private;
package Initialization_3 is
   type V is private
     with Preelaborable_Initialization;  -- ERROR:
private
   type V is record
      X : T;
   end record;
end Initialization_3;

with Initialization_0;
generic
   type T (<>) is limited private with Preelaborable_Initialization;
package Initialization_4 is
end Initialization_4;

with Initialization_0;
with Initialization_4;
procedure Initialization is

   type Local is record
      X : Integer;
   end record;

   task type Worker;

   B3 : constant Boolean := Local'Preelaborable_Initialization;     -- ERROR:

   package I1 is new Initialization_4 (Integer);                           -- OK.
   package I2 is new Initialization_4 (Local);  -- OK.
   package I3 is new Initialization_4 (Initialization_0.Full_Scalar);             -- OK.
   package I4 is new Initialization_4 (Initialization_0.Has_None);                -- ERROR:
   package I5 is new Initialization_4 (Initialization_0.Full_Call_OK);            -- ERROR:
   package I6 is new Initialization_4 (Worker);                            -- ERROR:

   task body Worker is
   begin
      null;
   end Worker;
begin
   null;
end Initialization;
