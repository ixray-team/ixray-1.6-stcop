#pragma once

// Goes into the body of every object component, next to its XREFLECT(Component) marker:
//
//	XREFLECT(Component)
//	struct TMyComponent
//	{
//		XPROPERTY(Debug, Name="Speed")
//		float Speed = 0.0f;
//		...
//		XCOMPONENT_BODY(TMyComponent)
//	};
//
// It names the component and lets the component hooks and the generated viewer code reach private members.
// The name must match the class name: the generated viewer table is keyed by it.
#define XCOMPONENT_BODY(Type) \
	friend struct ObjectComponents::TComponentTraits<Type>; \
	friend struct ObjectComponents::DebugAccess; \
	static const char* ComponentName() { return #Type; }

// For an XREFLECT(Debug) struct whose reflected fields are private.
#define XDEBUG_BODY() \
	friend struct ObjectComponents::DebugAccess;
