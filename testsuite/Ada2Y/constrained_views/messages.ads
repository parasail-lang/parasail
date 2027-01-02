with Ada.Finalization;
with Ada.Streams;

package Messages is

   subtype Size is Natural range 0 .. 40;

   type Message (Length : Size := 0) is record
      Text : String (1 .. Length);
   end record;

   procedure Get
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Item   : out Message);
   for Message'Read use Get;

   type Two is record
      First, Second : Message;
   end record;

   --  A tagged object is always constrained, RM 3.7.2 (3/3)

   type Managed (Length : Size := 0) is
     new Ada.Finalization.Limited_Controlled with null record;

   overriding procedure Initialize (Item : in out Managed);
   overriding procedure Finalize (Item : in out Managed);

end Messages;
