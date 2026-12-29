--  A controlled type that reports when its objects are finalized
with Ada.Finalization;
package Tickets is

   type Ticket is new Ada.Finalization.Controlled with record
      Id     : Natural := 0;
      Number : Integer := 0;
   end record;
   overriding procedure Adjust (Object : in out Ticket);
   overriding procedure Finalize (Object : in out Ticket);

   type Permit is new Ticket with record
      Fee : Integer := 7;
   end record;

   type Wallet is record
      First : Ticket;
      Count : Integer := 0;
   end record;

   type Envelope is record   --  only one component
      Inside : Ticket;
   end record;

   type Outer is record
      Inner : Wallet;
      Text  : String (1 .. 3) := "abc";
   end record;

   type Roll is array (Positive range <>) of Ticket;

   type Label (Length : Natural) is record
      Owner : Ticket;
      Text  : String (1 .. Length) := (others => 'x');
   end record;

   type Pass is limited record
      Holder : Ticket;
      Days   : Integer := 30;
   end record;

   package Office is
      --  Each function writes "new" and the number of its object
      function New_Ticket (Number : Integer) return Ticket;
      function New_Permit (Number : Integer) return Ticket'Class;
      function New_Wallet (Number : Integer) return Wallet;
      function New_Envelope (Number : Integer) return Envelope;
      function New_Outer (Number : Integer) return Outer;
      function New_Roll (Length : Positive) return Roll;
      function New_Label (Length : Natural) return Label;
      function New_Pass (Number : Integer) return Pass;
   end Office;

   procedure Show (Name : String; Value : Integer);
   --  Write the name, the value, and the number of tickets in use

   procedure Title (Name : String);
   --  Write a title, and complain if there are tickets in use

end Tickets;
