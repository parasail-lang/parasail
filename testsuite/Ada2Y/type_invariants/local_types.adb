--  Class-wide invariants of types that are not declared in a package, and of
--  types in instances
with Ada.Text_IO; use Ada.Text_IO;
procedure Local_Types is
   package Pk is
      type T is tagged private with Type_Invariant'Class => Is_Ok (T);
      function Is_Ok (X : T) return Boolean;
   private
      type T is tagged null record;
   end Pk;
   package body Pk is
      function Is_Ok (X : T) return Boolean is
      begin
         Put ("Is_Ok of T;");
         return True;
      end Is_Ok;
   end Pk;

   type Local is new Pk.T with null record;
   type Other is new Pk.T with record
      Value : Integer := 3;
   end record;
   overriding function Is_Ok (X : Other) return Boolean;
   type Third is new Other with null record;
   overriding function Is_Ok (X : Other) return Boolean is
   begin
      Put ("Is_Ok of Other" & X.Value'Image & ";");
      return True;
   end Is_Ok;

   package In_Body is
      procedure Run;
   end In_Body;
   package body In_Body is
      type Inner is new Pk.T with null record;
      overriding function Is_Ok (X : Inner) return Boolean;
      procedure Run is
         X : Inner;
      begin
         Put_Line (" Inner");
      end Run;
      overriding function Is_Ok (X : Inner) return Boolean is
      begin
         Put ("Is_Ok of Inner;");
         return True;
      end Is_Ok;
   end In_Body;

   generic
      type Element is tagged private;
   package Extensions is
      type More is new Element with private
        with Type_Invariant'Class => Is_Zero (More);
      function Is_Zero (X : More) return Boolean;
   private
      type More is new Element with record
         Count : Integer := 0;
      end record;
   end Extensions;
   package body Extensions is
      function Is_Zero (X : More) return Boolean is
      begin
         Put ("Is_Zero;");
         return X.Count = 0;
      end Is_Zero;
   end Extensions;
   type Plain is tagged null record;
   package More_Plain is new Extensions (Plain);
   package More_Local is new Extensions (Local);
begin
   declare X : Local; begin Put_Line (" Local"); end;
   declare X : Other; begin Put_Line (" Other"); end;
   declare X : Third; begin Put_Line (" Third"); end;
   In_Body.Run;
   declare
      type In_Block is new Pk.T with null record;
      X : In_Block;
   begin
      Put_Line (" In_Block");
   end;
   declare X : More_Plain.More; begin Put_Line (" More_Plain"); end;
   declare X : More_Local.More; begin Put_Line (" More_Local"); end;
end Local_Types;
