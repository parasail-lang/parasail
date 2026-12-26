--  Tasks as components, derived task types, failed activation

with Ada.Text_IO; use Ada.Text_IO;
procedure Components is
   package Pk is
      task type TT is
         entry Go (S : String);
      end TT;
      type Rec is record
         A : Integer := 1;
         T : TT;
      end record;
      type PT is limited private;
      procedure Use_It (X : in out PT);
      protected Lib is
         procedure Inc;
         function Get return Natural;
      private
         N : Natural := 0;
      end Lib;
   private
      type PT is new TT;
   end Pk;
   package body Pk is
      protected body Lib is
         procedure Inc2 is
         begin
            N := N + 2;
         end Inc2;
         procedure Inc is
         begin
            Inc2;
         end Inc;
         function Get return Natural is (N);
      end Lib;
      task body TT is
      begin
         accept Go (S : String) do
            Put_Line ("go " & S);
         end Go;
         Lib.Inc;
      end TT;
      procedure Use_It (X : in out PT) is
      begin
         X.Go ("pt");
      end Use_It;
   end Pk;
   use Pk;
begin
   declare
      R : Rec;
      type Arr is array (1 .. 3) of TT;
      A : Arr;
      P : PT;
      task X;
      task body X is
      begin
         raise Program_Error;
      end X;
   begin
      R.T.Go ("rec");
      for I in A'Range loop
         A (I).Go (Integer'Image (I));
      end loop;
      Use_It (P);
   end;
   Put_Line (Natural'Image (Lib.Get));
   declare
   begin
      declare
         task Bad;
         task body Bad is
            N : Positive := Integer'Value ("0");
         begin
            Put_Line ("no");
         end Bad;
      begin
         Put_Line ("no");
      end;
   exception
      when Tasking_Error => Put_Line ("activation failed");
   end;
end Components;
