# What the C side looks up by name (jni/shell.c, JNI_OnLoad), which R8 cannot see: renamed or
# removed, a minified app stops as it starts.
-keep class com.almightylisp.bolt.BoltNative { *; }
-keep class com.almightylisp.bolt.BoltNode { *; }
-keep class com.almightylisp.bolt.BoltView { *; }
