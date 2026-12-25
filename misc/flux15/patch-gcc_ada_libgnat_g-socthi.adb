--- gcc/ada/libgnat/g-socthi.adb.orig	2026-12-25 12:46:45 UTC
+++ gcc/ada/libgnat/g-socthi.adb
@@ -112,7 +112,7 @@ package body GNAT.Sockets.Thin is
      (Domain   : C.int;
       Typ      : C.int;
       Protocol : C.int) return C.int;
-   pragma Import (C, Syscall_Socket, "socket");
+   pragma Import (C, Syscall_Socket, "__gnat_socket");
 
    procedure Disable_SIGPIPE (S : C.int);
    pragma Import (C, Disable_SIGPIPE, "__gnat_disable_sigpipe");
