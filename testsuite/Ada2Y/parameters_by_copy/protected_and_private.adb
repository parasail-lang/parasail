with Ada.Text_IO; use Ada.Text_IO;
with Ada.Integer_Text_IO;
procedure Protected_And_Private is
   Failure : exception;
   V : Integer := 1;

   package P is
      type Acc is private;
      type Enum is private;
      type Der is private;
      procedure New_One (X : in out Acc; I : Integer; Fail : Boolean);
      procedure Next (X : in out Enum; Fail : Boolean);
      procedure Der_Set (X : in out Der; Fail : Boolean);
      function Get (X : Acc) return Integer;
      function Get (X : Enum) return String;
      function Get (X : Der) return String;
   private
      type Acc is access Integer;
      type Enum is (A, B, C) with Default_Value => A;
      type Base is access Integer;
      type Der is new Base;
   end P;
   package body P is
      procedure New_One (X : in out Acc; I : Integer; Fail : Boolean) is
      begin
         X := new Integer'(I);
         if Fail then
            raise Failure;
         end if;
      end New_One;
      procedure Next (X : in out Enum; Fail : Boolean) is
      begin
         X := Enum'Succ (X);
         if Fail then
            raise Failure;
         end if;
      end Next;
      procedure Der_Set (X : in out Der; Fail : Boolean) is
      begin
         X := new Integer'(3);
         if Fail then
            raise Failure;
         end if;
      end Der_Set;
      function Get (X : Acc) return Integer is (X.all);
      function Get (X : Enum) return String is (X'Image);
      function Get (X : Der) return String is (Boolean'Image (X = null));
   end P;
   use P;

   protected Prot is
      procedure Op (X : in out Integer; Fail : Boolean);
      entry Ent (X : in out Integer; Y : out Integer; Fail : Boolean);
   private
      N : Integer := 0;
   end Prot;
   protected body Prot is
      procedure Op (X : in out Integer; Fail : Boolean) is
      begin
         X := X + 1;
         N := N + 1;
         Put_Line ("Op" & V'Image & X'Image);
         if Fail then
            raise Failure;
         end if;
      end Op;
      entry Ent (X : in out Integer; Y : out Integer; Fail : Boolean)
        when True is
      begin
         X := X + 1;
         Y := 7;
         Put_Line ("Ent" & V'Image & X'Image);
         if Fail then
            raise Failure;
         end if;
      end Ent;
   end Prot;

   task T is
      entry E (X : in out Integer; Y : out Integer; Fail : Boolean);
   end T;
   task body T is
   begin
      loop
         begin
            select
               accept E (X : in out Integer; Y : out Integer; Fail : Boolean)
               do
                  X := X + 1;
                  Y := 8;
                  Put_Line ("E" & V'Image & X'Image);
                  if Fail then
                     raise Failure;
                  end if;
               end E;
            or
               terminate;
            end select;
         exception
            when Failure => null;
         end;
      end loop;
   end T;

   procedure Conv (X : in out Long_Float) is
   begin
      X := X * 2.0;
      raise Failure;
   end Conv;
   E1 : Enum;
   A1 : Acc;
   D1 : Der;
   W  : Integer := 0;
   F  : Float := 1.5;
   L  : Integer := 0;
begin
   Next (E1, False);
   New_One (A1, 1, False);
   begin
      New_One (A1, 2, True);
   exception
      when Failure => Put_Line ("private access" & Get (A1)'Image);
   end;
   begin
      Next (E1, True);
   exception
      when Failure => Put_Line ("private enumeration " & Get (E1));
   end;
   begin
      Der_Set (D1, True);
   exception
      when Failure => Put_Line ("private derived " & Get (D1));
   end;
   Prot.Op (V, False);  Put_Line (V'Image);
   begin
      Prot.Op (V, True);
   exception
      when Failure => Put_Line ("protected" & V'Image);
   end;
   Prot.Ent (V, W, False);  Put_Line (V'Image & W'Image);
   W := 0;
   begin
      Prot.Ent (V, W, True);
   exception
      when Failure => Put_Line ("protected entry" & V'Image & W'Image);
   end;
   T.E (V, W, False);  Put_Line (V'Image & W'Image);
   W := 0;
   begin
      T.E (V, W, True);
   exception
      when Failure => Put_Line ("task entry" & V'Image & W'Image);
   end;
   select
      T.E (V, W, True);
   or
      delay 5.0;
   end select;
exception
   when Failure =>
      Put_Line ("timed" & V'Image & W'Image);
      begin
         Conv (Long_Float (F));
      exception
         when Failure => Put_Line (Boolean'Image (F = 1.5));
      end;
      Ada.Integer_Text_IO.Get ("  42 ", V, L);
      Put_Line (V'Image & L'Image);
      begin
         Ada.Integer_Text_IO.Get ("  xx ", V, L);
      exception
         when others => Put_Line (V'Image & L'Image);
      end;
end Protected_And_Private;
