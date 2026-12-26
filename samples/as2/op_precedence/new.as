function F(a, b) {
    trace("F called with " + a + ", " + b + ", this is " + (this == _root ? "_root" : "new object"));
    this.prop = "prop";
    this.arg = a;
}
F.prototype.proto = "proto";
F.prototype.getSelf = function() { return this; };
F.prototype.method = function(x) { return "method(" + x + ")"; };

var ns = {};
ns.G = F;
ns.inner = {};
ns.inner.H = F;
var ctors = [F];
function getCtor() {
    trace("getCtor called, this is " + (this == _root ? "_root" : "new object"));
    return F;
}

// Basic
trace("1: " + new F().proto);            // (new F()).proto
trace("2: " + (new F()).proto);
trace("3: " + new F().prop);
trace("4: " + new F()["proto"]);
trace("5: " + new F()["pr" + "oto"]);
trace("6: " + typeof new F);             // no argument list
trace("7: " + (new F).proto);

// Arguments
trace("8: " + new F(1, 2).arg);
trace("9: " + new F(new F(3).arg, 4).arg);
trace("10: " + new F("a" + "b").arg);

// Chaining on the new object
trace("11: " + new F().method(5));
trace("12: " + new F().getSelf().prop);
trace("13: " + new F().proto.length);
trace("14: " + new F().proto.toUpperCase());
trace("15: " + new F()["getSelf"]()["prop"]);

// Member expressions as the constructor
trace("16: " + new ns.G().proto);        // (new ns.G()).proto
trace("17: " + new ns["G"]().proto);
trace("18: " + new ns.inner.H(6).arg);
trace("19: " + new ctors[0]().prop);
trace("20: " + new _root.F().prop);
trace("21: " + new this.F().prop);
trace("22: " + (new ns.G).proto);
trace("23: " + new F.prototype.xxx().prop);

// Parenthesised constructors
trace("24: " + new (F)().proto);
trace("25: " + new (ns.G)(7).arg);
trace("26: " + new (getCtor())().proto); // calls getCtor, constructs F
trace("27: " + new (ns).G().proto);      // edge

// Second argument list
trace("28: " + typeof new getCtor()());  // edge: (new getCtor())()

// Operators around new
trace("29: " + (new F() instanceof F));
trace("30: " + typeof new F().proto);    // typeof ((new F()).proto)
trace("31: " + !new F());
trace("32: " + (new F() == null));
trace("33: " + (true ? new F().prop : "no"));
trace("34: " + new F().proto + new F().prop);
trace("35: " + (new F().constructor == F));

// Assignment / update / delete targets
new F().prop = "assigned";               // SetMember on new object
trace("36: " + new F().arg++);           // edge
trace("37: " + delete new F().prop);     // edge

// Builtins
trace("38: " + new Array(3).length);
trace("39: " + new Array(1, 2, 3)[1]);
trace("40: " + new String("abc").length);
trace("41: " + new Object().toString());
trace("42: " + typeof new Date().getFullYear());

// Newlines
trace("43: " + new F()
    .proto);
trace("44: " + new
    F().prop);
trace("45: " + new ns
    .G()
    .proto);

// Nested new
trace("46: " + typeof new new getCtor());       // new (new getCtor())
trace("47: " + new new getCtor()().proto);      // (new (new getCtor())()).proto
trace("48: " + new new getCtor()(11).arg);

// Literal constructor
trace("49: " + new "F"().prop);                 // edge: string literal callee

// More member chains as the constructor
trace("50: " + new ns["inner"].H(12).arg);
trace("51: " + new ns.inner["H"](13).arg);
trace("52: " + typeof new ctors[0]);            // bracket callee, no argument list
trace("53: " + new ns.inner.H.prototype.constructor(14).arg);
trace("54: " + new ctors[ctors.length - 1](15).arg);

// More parenthesised constructors
trace("55: " + new (ns["G"])(16).arg);
trace("56: " + new ((getCtor()))().proto);
trace("57: " + new (new F().getSelf)().prop);   // edge: parenthesised member of a new object

// Calling computed values
trace("58: " + getCtor()(17, 18));              // calls the returned F as a function
trace("59: " + (getCtor())(19, 20));

// Complex arguments
trace("60: " + new F(getCtor(), new F(21).arg).arg);
trace("61: " + new F(new F(22)).arg.arg);
trace("62: " + new F(new F).arg.prop);

// More newlines
trace("63: " + new F
    (23).arg);
trace("64: " + new ns
    ["G"](24).arg);
trace("65: " + new new
    getCtor()().prop);
trace("66: " + new (getCtor())
    ().proto);

// Numeric constructor literals
trace("67: " + typeof new 1);                   // integer constructor, no arguments
trace("68: " + typeof new 1.5(2));               // float constructor with an argument

// Literal expressions as the constructor
trace("69: " + new function(a) { this.arg = a; }(25).arg);
trace("70: " + typeof new function() { this.x = 1; });
trace("71: " + new [F][0](26).arg);
trace("72: " + new {c: F}.c(27).arg);

// Constructors held in registers
function makeWith(C, x) { return new C(x).arg; }
function makeFrom(o, x) { return new o.G(x).arg; }
trace("73: " + makeWith(F, 28));
trace("74: " + makeFrom(ns, 29));

// Keyword-like constructors
trace("75: " + typeof new undefined());
trace("76: " + typeof new null);
trace("77: " + typeof new true());

// Computed constructor without an argument list
trace("78: " + typeof new (getCtor()));

// New as a statement
trace("79:");
new F(30);
