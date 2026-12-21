"""Exact rational post-hoc bounds for strict, finite binary64 arithmetic."""
from dataclasses import dataclass
from fractions import Fraction as Q
import math
import struct


def bits(v):
    return struct.unpack("<q",struct.pack("<d",v))[0]


def from_bits(u):
    return struct.unpack("<d",struct.pack("<q",u))[0]


def require(ok,why):
    if not ok:
        raise ValueError(why)


def local(value,rounded):
    require(math.isfinite(rounded),"nonfinite operation")
    # Distance to both midpoints is needed at a binade boundary. Use a
    # rational comparison to keep half a subnormal representable.
    got = Q(rounded)
    if value==got:
        return Q(0)
    neighbor = math.nextafter(rounded, -math.inf if value<got else math.inf)
    spacing = abs(got-Q(neighbor)) if math.isfinite(neighbor) else Q(math.ulp(rounded))
    residual = abs(value-got)
    require(residual*2 < spacing or residual*2 == spacing and not (bits(rounded)&1),
            "not rounded to nearest, ties to even")
    return residual


@dataclass(frozen=True)
class Bound:
    fp: float
    ideal: Q
    radius: Q

    def __post_init__(self):
        require(math.isfinite(self.fp) and self.radius>=0 and abs(Q(self.fp)-self.ideal)<=self.radius,
                "outside certified enclosure")

    @classmethod
    def given(cls,x):
        return cls(float(x),Q(x),Q(0))

    def __add__(self,y):
        v=self.fp+y.fp
        r=local(Q(self.fp)+Q(y.fp),v)
        return Bound(v,self.ideal+y.ideal,self.radius+y.radius+r)

    def __neg__(self):
        return Bound(-self.fp,-self.ideal,self.radius)

    def __sub__(self,y):
        return self+(-y)

    def __mul__(self,y):
        v=self.fp*y.fp
        r=local(Q(self.fp)*Q(y.fp),v)
        cross=abs(self.ideal)*y.radius+abs(y.ideal)*self.radius+self.radius*y.radius
        return Bound(v,self.ideal*y.ideal,cross+r)

    def divide(self,n):
        require(type(n) is int and 0<n<=1<<53,"invalid exact denominator")
        v=self.fp/n
        return Bound(v,self.ideal/n,self.radius/n+local(Q(self.fp)/n,v))

    def check(self,raw):
        value=from_bits(raw)
        require(raw==bits(self.fp),"different binary64 evaluation")
        require(abs(Q(value)-self.ideal)<=self.radius,"error outside bound")


ZERO=Bound.given(0)
ONE=Bound.given(1)


def compensated(terms):
    """Check the error-free transform at every step. Bound both low-word additions."""
    hi=lo=0.0
    reference=radius=Q(0)
    for item in terms:
        x=item.fp
        t=hi+x
        local(Q(hi)+Q(x),t)
        a,b=(hi,x) if abs(hi)>=abs(x) else (x,hi)
        first=a-t
        local(Q(a)-Q(t),first)
        correction=first+b
        local(Q(first)+Q(b),correction)
        require(Q(t)+Q(correction)==Q(hi)+Q(x),"lost compensation")
        u=lo+correction
        radius+=item.radius+local(Q(lo)+Q(correction),u)
        reference+=item.ideal
        hi,lo=t,u
    return Bound(hi+lo,reference,radius+local(Q(hi)+Q(lo),hi+lo))


def expm1(x):
    """The first omitted term has degree 19. Later ratios are at most 1/40."""
    require(abs(x)<=0.5,"outside Taylor branch")
    t=Bound.given(x)
    a=ONE
    for i in reversed(range(2,19)):
        a=ONE+t.divide(i)*a
    result=t*a
    polynomial=sum((Q(x)**i/math.factorial(i) for i in range(1,19)),Q(0))
    require(result.ideal==polynomial,"Taylor coefficients")
    tail=abs(Q(x))**19/math.factorial(19)*Q(40,39)
    return result,tail


def panel(k,nodes):
    """Integrate x^k on [-1,1]. Keep error of the stored table separate."""
    require(type(k) is int and 0<=k<=15 and len(nodes)==4,"invalid Gauss rule")
    def power(x):
        v=ONE
        for _ in range(k):
            v=v*x
        return v
    terms=[]
    for w,x in nodes:
        t=Bound.given(x)
        terms.append(Bound.given(w)*(power(-t)+power(t)))
    a,b,c,d=terms
    result=(a+b)+(c+d)
    exact=Q(0) if k%2 else Q(2,k+1)
    require(abs(result.ideal-exact)<=Q(1,1<<51),"quadrature table inaccurate")
    return result,abs(result.ideal-exact)


def blocks(xs):
    for i in range(0,len(xs),128):
        block=xs[i:i+128]
        whole=len(block)//4*4
        yield block[:whole],block[whole:]


def reduce4(xs):
    def part(full,rest):
        a,b,c,d=[sum(full[k::4],ZERO) for k in range(4)]
        return sum(rest,(a+b)+(c+d))
    return compensated(part(full,rest) for full,rest in blocks(xs))


def raw_moments(xs):
    first,second=[],[]
    for full,rest in blocks(xs):
        a=b=c=d=ZERO
        for i in range(0,len(full),4):
            x,y,u,v=full[i:i+4]
            a=a+(x+y)
            b=b+(u+v)
            c=c+(x*x+y*y)
            d=d+(u*u+v*v)
        first.append(sum(rest,a+b))
        second.append(sum((x*x for x in rest),c+d))
    return compensated(first),compensated(second)


def sample(values):
    """Return bounds on the exact mean and unbiased sample variance."""
    n=len(values)
    require(n>=2,"sample needs at least two values")
    xs=list(map(Bound.given,values))
    path="centered"
    if n>=128:
        s,raw=raw_moments(xs)
        mean=s.divide(n)
        removed=s*mean
        q=raw-removed
        if q.fp>0.25*raw.fp and removed.fp>1e-10*raw.fp:
            path="raw"
    if path=="centered":
        mean=compensated(xs).divide(n)
        # The centered identity holds for any pivot, including a rounded mean.
        pivot=Bound.given(mean.fp)
        diffs=[x-pivot for x in xs]
        delta=reduce4(diffs)
        q=reduce4([x*x for x in diffs])-delta*delta.divide(n)
    require(q.fp>=0,"negative centered moment")
    variance=q.divide(n-1)
    exact=sum(map(Q,values),Q(0))/n
    reference=sum(((Q(x)-exact)**2 for x in values),Q(0))/(n-1)
    require(mean.ideal==exact and variance.ideal==reference,"moment identity")
    return mean,variance,path
