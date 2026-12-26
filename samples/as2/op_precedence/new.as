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

// Absolutely crazy: deep nesting
trace("80: " + new F(new F(new F(new F(31).arg).arg).arg).arg);
trace("81: " + typeof new new new F);                         // new (new (new F))
trace("82: " + typeof new new new getCtor()()());             // new (new (new getCtor())())()
trace("83: " + new new function() { this.x = F; }().x(32).arg); // new ((new function(){...}()).x)(32)
trace("84: " + typeof new getCtor()()());                     // ((new getCtor())())()

// Absolutely crazy: new inside the constructor expression
trace("85: " + new ctors[new F(0).arg](33).arg);
trace("86: " + new ns[new F("G").arg](34).arg);
trace("87: " + new (new F(F).arg)(35).arg);
trace("88: " + new (new F().getSelf())().prop);

// Absolutely crazy: expressions inside parenthesised constructors
trace("89: " + new (true ? F : ns.G)(36).arg);
trace("90: " + new (ns.G = F)(37).arg);
trace("91: " + new (ns.G || F)(38).arg);
trace("92: " + new ("F")().prop);                             // parenthesised string
trace("93: " + typeof new (1)());                             // parenthesised number
trace("94: " + new (function(a) { this.arg = a; })(39).arg);  // parenthesised function

// Absolutely crazy: literal callees with member chains
trace("95: " + typeof new "F".substr());
trace("96: " + typeof new "F"["length"]);
trace("97: " + typeof new {});
trace("98: " + typeof new []);
trace("99: " + new [F, ns.G][1](40).arg);
trace("100: " + new {a: {b: F}}.a.b(41).arg);
trace("101: " + new {a: [F]}["a"][0](42).arg);
trace("102: " + new function() {}.prototype.x);

// Absolutely crazy: long member chains
trace("103: " + new ns["G"]["prototype"]["constructor"](43).arg);
trace("104: " + new F().getSelf().getSelf().getSelf().arg);
trace("105: " + new F()["get" + "Self"]()["get" + "Self"]().proto);
trace("106: " + new _root["F"](44).arg);
trace("107: " + new this["F"](45).arg);
trace("108: " + new _global.Array(3).length);

// Absolutely crazy: operators wrapped around new
trace("109: " + -new F(46).arg);
trace("110: " + typeof void new F(47));
trace("111: " + (new F(48) && new F(49)).arg);
trace("112: " + (new F(50) || 0).arg);
trace("113: " + (new F() instanceof new F().constructor));
trace("114: " + (new F(51).arg + new F(52).arg * new F(53).arg));
trace("115: " + ++new F(54).arg);
trace("116: " + (new F(55).arg += 5));
trace("117: " + new F(56)["arg"]--);
trace("118: " + delete new ns.G().prop);
trace("119: " + (new F(57).arg == new F(57).arg ? new F(58).arg : new F(59).arg));
trace("120: " + !!new F);
trace("121: " + typeof typeof new F);

// Absolutely crazy: arguments
trace("122: " + new F(ns.x = 60).arg);
trace("123: " + new F(function() { return 61; }).arg());
trace("124: " + new F(new F, new F).arg.proto);
trace("125: " + new F([62, 63], {k: 64}).arg[1]);
trace("126: " + new F(
    65
    ,
    66
).arg);
trace("127: " + new F(typeof new F(67)).arg);

// Absolutely crazy: comments and whitespace
trace("128: " + new /* comment */ F(68).arg);
trace("129: " + new // comment
    F(69).arg);
trace("130: " + new
    ns
    .
    G
    (
    70
    )
    .
    arg);
trace("131: " + new ctors
    [
    0
    ]
    (71).arg);
trace("132: " + new F() . proto);

// Absolutely crazy: inside functions
function Rec(n) {
    this.n = n;
    if (n > 0) {
        this.child = new arguments.callee(n - 1);
    }
}
trace("133: " + new Rec(2).child.child.n);
function argCtor() { return new arguments[0](arguments[1]).arg; }
trace("134: " + argCtor(F, 72));
function localCtor() {
    var C = F;
    var o = new C(73);
    var p = new o.constructor(74);
    return o.arg + p.arg;
}
trace("135: " + localCtor());
ns.make = function(x) { return new this.G(x).arg; };
trace("136: " + ns.make(75));
function thisCtor() { return typeof new this; }
trace("137: " + thisCtor());

// Absolutely crazy: control flow
if (new F(76).arg) {
    trace("138: if");
}
for (var k in new F(77)) {
    trace("139: " + k);
}
with (new F(78)) {
    trace("140: " + arg);
}
var made = new F(79), made2 = new ns.G;
trace("141: " + made.arg + made2.proto);
trace("142: " + (made = new F(80)).arg);

// Absolutely crazy: statements
new F().method(81);
new F(82).arg++;
delete new F(83).arg;
new new getCtor()();
new F;
