--  The collection of a local access type is finalized with its scope
with Ada.Text_IO; use Ada.Text_IO; with Ada.Finalization; with Ada.Unchecked_Deallocation; with Counted; use Counted;
procedure Collections is
   My : exception;
   procedure Rec (N : Integer) is
      type A is access T;
      X : A := new T;
      procedure Inner is Y : A := new T; begin Y.N := 100 + N; end Inner;
   begin
      X.N := N; Inner;
      if N < 3 then Rec (N + 1); end if;
      if N = 2 then raise My; end if;
      Put_Line ("leaving" & N'Image);
   exception when My => Put_Line ("handler" & N'Image); raise;
   end Rec;
   procedure Free_It is
      type A is access T;
      procedure Free is new Ada.Unchecked_Deallocation (T, A);
      type B is new A;
      X : A := new T; Y : A := new T; Z : B := new T;
   begin
      X.N := 1; Y.N := 2; Z.N := 3; Free (X); Put_Line ("freed");
   end Free_It;
   generic package G is type A is access T; X : A := new T'(Make (20)); end G;
   procedure Use_G is package I is new G; begin Put_Line (I.X.N'Image); end Use_G;
   procedure With_Task is
      type A is access T;
      task type TT; task body TT is X : A := new T'(Make (30)); begin null; end TT;
   begin
      declare X, Y : TT; begin null; end;
      Put_Line ("tasks done");
   end With_Task;
   function Fn return Integer is
      type A is access T; X : A := new T'(Make (40));
   begin
      for I in 1 .. 2 loop
         declare type B is access T; Y : B := new T'(Make (40 + I)); begin if I = 2 then return X.N; end if; end;
      end loop;
      return 0;
   end Fn;
   procedure Rec_List is
      type Node; type Link is access Node;
      type Node is record Item : T; Next : Link; end record;
      L : Link;
   begin
      for I in 1 .. 3 loop L := new Node'(Item => Make (50 + I), Next => L); end loop;
   end Rec_List;
   task type Plain (N : Integer); task body Plain is begin delay 0.05; Put_Line ("task" & N'Image); end Plain;
begin
   begin Rec (1); exception when My => Put_Line ("My"); end;
   Free_It; Use_G; With_Task; Put_Line (Fn'Image); Rec_List;
   declare type PA is access Plain; X : PA := new Plain (1); begin null; end;
   Put_Line ("end");
end Collections;
