-----------------------------------------------------------------------
--  servlet-server-sc -- Servlet Server on top of Simple Components
--  Copyright (C) 2026 Stephane Carrez
--  Written by Stephane Carrez (Stephane.Carrez@gmail.com)
--  SPDX-License-Identifier: Apache-2.0
-----------------------------------------------------------------------

private with Ada.Exceptions;
with Ada.Strings.Unbounded;

with GNAT.Sockets;
with GNAT.Sockets.Server;

with Servlet.Parts.SC;
private with GNAT.Sockets.Connection_State_Machine.HTTP_Server;
package Servlet.Server.SC is

   type Web_Container is new Container with private;

   --  Start the applications that have been registered.
   overriding
   procedure Start (Server : in out Web_Container);

   --  Configure the server before starting it.
   overriding
   procedure Configure (Server : in out Web_Container;
                        Config : in Configuration);

   overriding
   procedure Finalize (Server : in out Web_Container);

private

   package HTTP_Server renames GNAT.Sockets.Connection_State_Machine.HTTP_Server;

   type Web_Container_Access is access all Web_Container'Class;

   overriding
   procedure Initialize (Instance : in out Web_Container);

   --  Factory to create the HTTP client connection objects.
   type Servlet_Factory is new GNAT.Sockets.Server.Connections_Factory with record
      Request_Length  : Positive := 8192;
      Input_Size      : GNAT.Sockets.Server.Buffer_Length := 65536;
      Output_Size     : GNAT.Sockets.Server.Buffer_Length := 65536;
      Max_Connections : Positive := 100;
   end record;
   type Servlet_Factory_Ptr is access all Servlet_Factory;

   overriding
   function Create (Factory  : access Servlet_Factory;
                    Listener : access GNAT.Sockets.Server.Connections_Server'Class;
                    From     : GNAT.Sockets.Sock_Addr_Type)
                   return GNAT.Sockets.Server.Connection_Ptr;

   --  Destination that accumulates the request body in memory.
   type Body_Destination is new HTTP_Server.Content_Destination with record
      Buffer : Ada.Strings.Unbounded.Unbounded_String;
   end record;

   overriding
   procedure Put (Dest : in out Body_Destination;
                  Data : in String);

   --  Destination that accumulates one multipart part in memory.
   type Part_Destination is new HTTP_Server.Content_Destination with record
      Parts        : Servlet.Parts.SC.Part_List;
      Buffer       : Ada.Strings.Unbounded.Unbounded_String;
      Name         : Ada.Strings.Unbounded.Unbounded_String;
      Filename     : Ada.Strings.Unbounded.Unbounded_String;
      Content_Type : Ada.Strings.Unbounded.Unbounded_String;
   end record;

   overriding
   procedure Put (Dest : in out Part_Destination;
                  Data : in String);

   overriding
   procedure Commit (Dest : in out Part_Destination);

   type Body_Destination_Ptr is access all Body_Destination;
   type Part_Destination_Ptr is access all Part_Destination;

   --  HTTP client connection that dispatches the requests to the servlet container.
   type Servlet_Client
        (Listener       : access GNAT.Sockets.Server.Connections_Server'Class;
         Request_Length : Positive;
         Input_Size     : GNAT.Sockets.Server.Buffer_Length;
         Output_Size    : GNAT.Sockets.Server.Buffer_Length)
      is new HTTP_Server.HTTP_Client
           (Listener       => Listener,
            Request_Length => Request_Length,
            Input_Size     => Input_Size,
            Output_Size    => Output_Size)
      with
   record
      Parts : Servlet.Parts.SC.Part_List;
      Raw   : Body_Destination_Ptr;
      Part  : Part_Destination_Ptr;
   end record;

   overriding
   procedure Initialize (Client : in out Servlet_Client);

   overriding
   procedure Finalize (Client : in out Servlet_Client);

   overriding
   procedure Do_Body (Client : in out Servlet_Client);

   overriding
   procedure Body_Error (Client  : in out Servlet_Client;
                         Content : in out HTTP_Server.Content_Destination'Class;
                         Error   : in Ada.Exceptions.Exception_Occurrence);

   overriding
   procedure Do_Delete (Client : in out Servlet_Client);

   overriding
   procedure Do_Get (Client : in out Servlet_Client);

   overriding
   procedure Do_Head (Client : in out Servlet_Client);

   overriding
   procedure Do_Options (Client : in out Servlet_Client);

   overriding
   procedure Do_Patch (Client : in out Servlet_Client);

   overriding
   procedure Do_Post (Client : in out Servlet_Client);

   overriding
   procedure Do_Put (Client : in out Servlet_Client);

   overriding
   procedure Do_Trace (Client : in out Servlet_Client);

   type Web_Container is new Container with record
      Conf    : Configuration;
      Factory : Servlet_Factory_Ptr := null;
      Srv     : GNAT.Sockets.Server.Connections_Server_Ptr := null;
   end record;

end Servlet.Server.SC;
