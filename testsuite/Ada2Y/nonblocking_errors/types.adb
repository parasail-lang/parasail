--  Nonblocking types, overriding, generic units, and access values (RM 9.5,
--  3.10.2, 4.6)
with Ada.Finalization;
procedure Types is
   package Pack is
      procedure Slow;
      procedure Fast with Nonblocking;
      function Value return Integer;

      type Plain is record
         A : Integer;
      end record;
      type Part is record
         A : Integer;
      end record with Nonblocking;

      type R is record
         X : Part;
         Y : Plain;                                  --  can block
         Z : Integer := Value;                       --  blocks
      end record with Nonblocking;
      type Row is array (1 .. 2, 1 .. 2) of Plain
        with Nonblocking;                            --  Plain can block
      type Good_Row is array (1 .. 2) of Part with Nonblocking;

      type Root is tagged null record;
      procedure Op (X : Root) with Nonblocking;
      type Child is new Root with null record;
      overriding procedure Op (X : Child)
        with Nonblocking => False;                   --  overrides

      type Handle is new Ada.Finalization.Controlled with null record
        with Nonblocking;                            --  see Finalize
      overriding procedure Finalize (X : in out Handle);

      type Action is access procedure;
      type Free_Action is access procedure with Nonblocking;
   end Pack;
   package body Pack is
      procedure Slow is null;
      procedure Fast is null;
      function Value return Integer is (1);
      procedure Op (X : Root) is null;
      procedure Op (X : Child) is null;
      procedure Finalize (X : in out Handle) is null;
   end Pack;
   use Pack;

   generic
      type T is private with Nonblocking;
      with procedure P with Nonblocking;
   package G with Nonblocking is
      type Box is record
         C : T;
      end record;
      procedure Call;  procedure Own is null;
      function Ref return Free_Action is (Own'Access);
   end G;
   package body G is
      procedure Call is
      begin
         P;
      end Call;
   end G;
   generic
      type T is private;
      with procedure P;
   package H is
      type Box is record
         C : T;                                      --  OK, a formal type
      end record with Nonblocking;
      procedure Call with Nonblocking;
   end H;
   package body H is
      procedure Call is
      begin
         P;                                          --  OK, a formal
      end Call;
   end H;
   package G1 is new G (Part, Fast);
   package G2 is new G (Plain, Fast);                --  Plain
   package G3 is new G (Part, Slow);                 --  Slow
   package H1 is new H (Part, Fast);
   package H2 is new H (Part, Slow);

   A : Action := Slow'Access;
   F : Free_Action := Fast'Access;
   procedure User with Nonblocking;
   procedure User is
   begin
      G1.Call;
      H1.Call;
      H2.Call;                                       --  calls Slow
   end User;
begin
   F := Slow'Access;                                 --  Slow
   A := Action (F);
   F := Free_Action (A);                             --  Action
end Types;
