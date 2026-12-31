with Ada.Assertions; use Ada.Assertions;
with Ada.Text_IO; use Ada.Text_IO;
--  Calls with names of all kinds that denote a value of an access type with
--  the aspect Pre, RM 6.1.1 (40/5).  Each of them should fail.
procedure Names is
   type Act is access procedure (N : Integer) with Pre => N > 0;
   type Plain is access procedure (N : Integer);

   procedure Show (N : Integer) is
   begin
      Put_Line ("not checked" & N'Image);
   end Show;

   type Rec is record
      F : Act := Show'Access;
   end record;
   type Rec_Ptr is access Rec;
   type Row is array (1 .. 2) of Act;
   type Row_Ptr is access Row;
   type Act_Ptr is access Act;
   subtype Some_Act is not null Act;
   type Maker is access function return Act;

   function Give return Act is (Show'Access);
   function Make (N : Integer) return Act is (Show'Access);
   function Make (B : Boolean) return Plain is (Show'Access);
   function Make_Rec (N : Integer) return Rec is ((F => Show'Access));
   function Make_Ptr return Rec_Ptr is (new Rec);

   package P is
      V : Act := Show'Access;
   end P;

   V  : Act := Show'Access;
   W  : constant Plain := Show'Access;
   R  : Rec;
   RP : constant Rec_Ptr := new Rec;
   A  : Row := (others => Show'Access);
   AP : constant Row_Ptr := new Row'(others => Show'Access);
   VP : constant Act_Ptr := new Act'(Show'Access);
   M  : constant Maker := Give'Access;
   Also_V : Act renames V;

   procedure As_In (F : Act) is
   begin
      F (0);
   end As_In;

   procedure As_In_Out (F : in out Act) is
   begin
      F.all (0);
   end As_In_Out;

   procedure Try (Number : Positive) is
   begin
      case Number is
         when 1 => V (0);
         when 2 => V.all (N => 0);
         when 3 => Act (W) (0);
         when 4 => Give.all (0);
         when 5 => Make (1) (0);
         when 6 => Make (1).all (0);
         when 7 => Make_Rec (1).F (0);
         when 8 => Make_Ptr.F (0);
         when 9 => R.F (0);
         when 10 => RP.F.all (0);
         when 11 => RP.all.F (0);
         when 12 => A (1) (0);
         when 13 => AP (1) (0);
         when 14 => VP.all (0);
         when 15 => VP.all.all (0);
         when 16 => Act'(V) (0);
         when 17 => Some_Act (V) (0);
         when 18 => M.all.all (0);
         when 19 => P.V (0);
         when 20 => Names.V (0);
         when 21 => Also_V (0);
         when 22 => As_In (V);
         when 23 => As_In_Out (V);
         when others =>
            for F of A loop
               F (0);
            end loop;
      end case;
   exception
      when Assertion_Error => Put (Number'Image);
   end Try;
begin
   for I in 1 .. 24 loop
      Try (I);
   end loop;
   New_Line;
   --  These have no contract
   W (0);
   Plain (V) (0);
   Make (True) (0);
end Names;
