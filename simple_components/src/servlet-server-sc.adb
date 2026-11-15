-----------------------------------------------------------------------
--  servlet-server-sc -- Servlet Server on top of Simple Components
--  Copyright (C) 2026 Stephane Carrez
--  Written by Stephane Carrez (Stephane.Carrez@gmail.com)
--  SPDX-License-Identifier: Apache-2.0
-----------------------------------------------------------------------
with Ada.Characters.Handling;
with Ada.Strings.Fixed;
with Ada.Unchecked_Deallocation;

with Servlet.Requests.SC;
with Servlet.Responses.SC;

with Util.Log.Loggers;
with Util.Strings;
package body Servlet.Server.SC is

   use Ada.Strings.Unbounded;
   use GNAT.Sockets;
   use GNAT.Sockets.Server;
   use HTTP_Server;
   use type Servlet.Parts.SC.Part_List;

   Log : constant Util.Log.Loggers.Logger := Util.Log.Loggers.Create ("Servlet.Server.SC");

   function Extract_Parameter (Header : in String;
                               Name   : in String) return String;

   --  The servlet container that receives the requests.
   Server : Web_Container_Access;

   --  Compare two strings ignoring the case.
   function Equal_Ignore_Case (Left, Right : in String) return Boolean;

   function Equal_Ignore_Case (Left, Right : in String) return Boolean is
   begin
      if Left'Length /= Right'Length then
         return False;
      end if;
      for I in Left'Range loop
         if Ada.Characters.Handling.To_Lower (Left (I))
           /= Ada.Characters.Handling.To_Lower (Right (I + (Right'First - Left'First)))
         then
            return False;
         end if;
      end loop;
      return True;
   end Equal_Ignore_Case;

   --  Extract a quoted parameter (name="value") from a Content-Disposition header.
   function Extract_Parameter (Header : in String;
                               Name   : in String) return String is
      Key : constant String := Ada.Characters.Handling.To_Lower (Name) & '=';
   begin
      for I in Header'First .. Header'Last - Key'Length + 1 loop
         if Equal_Ignore_Case (Header (I .. I + Key'Length - 1), Key) then
            declare
               First : Natural := I + Key'Length;
               Last  : Natural;
            begin
               while First <= Header'Last and then Header (First) = ' ' loop
                  First := First + 1;
               end loop;
               if First <= Header'Last and then Header (First) = '"' then
                  First := First + 1;
                  Last  := Ada.Strings.Fixed.Index (Header, """", First);
                  if Last = 0 then
                     return Header (First .. Header'Last);
                  else
                     return Header (First .. Last - 1);
                  end if;
               else
                  Last := Ada.Strings.Fixed.Index (Header, ";", First);
                  if Last = 0 then
                     return Ada.Strings.Fixed.Trim (Header (First .. Header'Last),
                                                    Ada.Strings.Both);
                  else
                     return Ada.Strings.Fixed.Trim (Header (First .. Last - 1),
                                                    Ada.Strings.Both);
                  end if;
               end if;
            end;
         end if;
      end loop;
      return "";
   end Extract_Parameter;

   --  Process the HTTP request by dispatching it to the servlet container.
   procedure Process_Request (Client : in out Servlet_Client);

   procedure Process_Request (Client : in out Servlet_Client) is
      Req  : Servlet.Requests.SC.Request;
      Resp : Servlet.Responses.SC.Response;
   begin
      if Client.Parts = null then
         Servlet.Parts.SC.New_Part_List (Client.Parts);
      end if;
      Req.Set_Request (Client => Client'Unchecked_Access);
      Req.Set_Body (Content => To_String (Client.Raw.Buffer));
      Req.Set_Parts (Parts => Client.Parts);
      Resp.Set_Client (Client => Client'Unchecked_Access);
      Server.all.Service (Req, Resp);
      Resp.Send_Response;
      --  Reset the per-request state for the next request on this connection.
      Servlet.Parts.SC.Clear_Part_List (Client.Parts);
      Client.Raw.Buffer := Null_Unbounded_String;
   exception
      when E : others =>
         Log.Error ("Error while processing the request: {0}",
                    Ada.Exceptions.Exception_Information (E));
         if Client.Parts /= null then
            Servlet.Parts.SC.Clear_Part_List (Client.Parts);
         end if;
         Client.Raw.Buffer := Null_Unbounded_String;
         declare
            C : HTTP_Client renames HTTP_Client (Client);
         begin
            Reply_Text (C, 500, "Internal Server Error", "Internal Server Error");
         end;
   end Process_Request;

   overriding
   procedure Initialize (Client : in out Servlet_Client) is
   begin
      Log.Error ("Initialize client");
      Initialize (HTTP_Client (Client));
      Client.Raw  := new Body_Destination;
      Client.Part := new Part_Destination;
   end Initialize;

   overriding
   procedure Finalize (Client : in out Servlet_Client) is
      procedure Free is
        new Ada.Unchecked_Deallocation
          (Object => Body_Destination,
           Name => Body_Destination_Ptr);
      procedure Free is
        new Ada.Unchecked_Deallocation
          (Object => Part_Destination,
           Name => Part_Destination_Ptr);
   begin
      Log.Error ("Closing client");
      Free (Client.Raw);
      Free (Client.Part);
   end Finalize;

   overriding
   procedure Body_Error (Client  : in out Servlet_Client;
                         Content : in out HTTP_Server.Content_Destination'Class;
                         Error   : in Ada.Exceptions.Exception_Occurrence) is
      pragma Unreferenced (Client, Content);
   begin
      Log.Error ("Error while receiving the request body: {0}",
                 Ada.Exceptions.Exception_Information (Error));
   end Body_Error;

   overriding
   procedure Do_Body (Client : in out Servlet_Client) is
      CT : constant String := Get_Header (HTTP_Client (Client), Content_Type_Header);
   begin
      if CT'Length >= 9
        and then Equal_Ignore_Case (Ada.Strings.Fixed.Head (CT, 9), "multipart")
      then
         --  Multipart body: receive the current part and save it.
         declare
            Disp : constant String :=
                     Get_Multipart_Header (HTTP_Client (Client), Content_Disposition_Header);
         begin
            if Client.Parts = null then
               Servlet.Parts.SC.New_Part_List (Client.Parts);
            end if;
            Client.Part.Buffer       := Null_Unbounded_String;
            Client.Part.Parts        := Client.Parts;
            Client.Part.Name         :=
              To_Unbounded_String (Extract_Parameter (Disp, "name"));
            Client.Part.Filename     :=
              To_Unbounded_String (Extract_Parameter (Disp, "filename"));
            Client.Part.Content_Type :=
              To_Unbounded_String (Get_Multipart_Header (HTTP_Client (Client),
                                                          Content_Type_Header));
            Receive_Body (HTTP_Client (Client), Content => Client.Part);
         end;
      elsif CT'Length >= 33
        and then Equal_Ignore_Case (Ada.Strings.Fixed.Head (CT, 33),
                                    "application/x-www-form-urlencoded")
      then
         --  CGI form: receive the body as key/value pairs.
         Receive_Body (HTTP_Client (Client));
      else
         --  Other content: buffer the body in memory.
         Receive_Body (HTTP_Client (Client), Content => Client.Raw);
      end if;
   end Do_Body;

   overriding
   procedure Do_Delete (Client : in out Servlet_Client) is
   begin
      Process_Request (Client);
   end Do_Delete;

   overriding
   procedure Do_Get (Client : in out Servlet_Client) is
   begin
      Process_Request (Client);
   end Do_Get;

   overriding
   procedure Do_Head (Client : in out Servlet_Client) is
   begin
      Process_Request (Client);
   end Do_Head;

   overriding
   procedure Do_Options (Client : in out Servlet_Client) is
   begin
      Process_Request (Client);
   end Do_Options;

   overriding
   procedure Do_Patch (Client : in out Servlet_Client) is
   begin
      Process_Request (Client);
   end Do_Patch;

   overriding
   procedure Do_Post (Client : in out Servlet_Client) is
   begin
      Process_Request (Client);
   end Do_Post;

   overriding
   procedure Do_Put (Client : in out Servlet_Client) is
   begin
      Process_Request (Client);
   end Do_Put;

   overriding
   procedure Do_Trace (Client : in out Servlet_Client) is
   begin
      Process_Request (Client);
   end Do_Trace;

   overriding
   procedure Put (Dest : in out Body_Destination;
                  Data : in String) is
   begin
      Append (Dest.Buffer, Data);
   end Put;

   overriding
   procedure Put (Dest : in out Part_Destination;
                  Data : in String) is
   begin
      Append (Dest.Buffer, Data);
   end Put;

   overriding
   procedure Commit (Dest : in out Part_Destination) is
   begin
      if Dest.Parts /= null then
         Servlet.Parts.SC.Create_Part
           (Parts        => Dest.Parts,
            Name         => To_String (Dest.Name),
            Filename     => To_String (Dest.Filename),
            Content_Type => To_String (Dest.Content_Type),
            Content      => To_String (Dest.Buffer));
      end if;
      Dest.Buffer := Null_Unbounded_String;
   end Commit;

   --  Create a new HTTP client connection object.
   overriding
   function Create (Factory  : access Servlet_Factory;
                    Listener : access Connections_Server'Class;
                    From     : Sock_Addr_Type) return Connection_Ptr is
      pragma Unreferenced (From);
   begin
      if Get_Clients_Count (Listener.all) < Factory.Max_Connections then
         return new Servlet_Client
           (Listener       => Listener,
            Request_Length => Factory.Request_Length,
            Input_Size     => Factory.Input_Size,
            Output_Size    => Factory.Output_Size);
      else
         return null;
      end if;
   end Create;

   overriding
   procedure Initialize (Instance : in out Web_Container) is
   begin
      Instance.Factory := new Servlet_Factory;
      Server := Instance'Unchecked_Access;
   end Initialize;

   ----------------------
   --  Start the applications that have been registered.
   ----------------------
   overriding
   procedure Start (Server : in out Web_Container) is
   begin
      Log.Info ("Starting server on port {0}",
                Util.Strings.Image (Server.Conf.Listening_Port));

      Container (Server).Start;

      if Ada.Strings.Unbounded.Length (Server.Conf.Upload_Directory) > 0 then
         Servlet.Parts.SC.Set_Upload_Directory
           (To_String (Server.Conf.Upload_Directory));
      end if;
      Server.Srv := new Connections_Server
        (Factory => Server.Factory.all'Access,
         Port    => Port_Type (Server.Conf.Listening_Port));
   end Start;

   ----------------------
   --  Configure the server before starting it.
   ----------------------
   overriding
   procedure Configure (Server : in out Web_Container;
                        Config : in Configuration) is
   begin
      Server.Conf := Config;
      if Server.Factory /= null then
         Server.Factory.Max_Connections := Config.Max_Connection;
         Server.Factory.Request_Length  := Config.Input_Line_Size_Limit;
         Server.Factory.Output_Size     := Buffer_Length (Config.Buffer_Size);
      end if;
   end Configure;

   overriding
   procedure Finalize (Server : in out Web_Container) is
      procedure Free is
        new Ada.Unchecked_Deallocation (Object => Connections_Server'Class,
                                        Name => Connections_Server_Ptr);
   begin
      Free (Server.Srv);
   end Finalize;

end Servlet.Server.SC;
