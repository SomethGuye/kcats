using DataStructures
codepoints = Dict{String,UInt8}([
    ("pop",0x00),
    ("dup",0x01),
    ("flip",0x02),
    ("bring",0x03),
    ("if",0x04),
    ("set",0x05),
    ("get",0x06),
    ("input",0x07),
    ("inputstr",0x08),
    ("output",0x09),
    ("and",0x0A),
    ("or",0x0B),
    ("not",0x0C),
    ("bool",0x0D),
    ("#",0x0E),
    ("-",0x0F),
    ("0",0x10),
    ("1",0x11),
    ("2",0x12),
    ("3",0x13),
    ("4",0x14),
    ("5",0x15),
    ("6",0x16),
    ("7",0x17),
    ("8",0x18),
    ("9",0x19),
    ("A",0x1A),
    ("B",0x1B),
    ("C",0x1C),
    ("D",0x1D),
    ("E",0x1E),
    ("F",0x1F),
    ("add",0x20),
    ("sub",0x21),
    ("mul",0x22),
    ("div",0x23),
    ("mod",0x24),
    ("divmod",0x25),
    ("gt",0x26),
    ("lt",0x27),
    ("eq",0x28),
    ("ge",0x29),
    ("le",0x2A),
    ("ne",0x2B),
    ("[",0x2C),
    ("]",0x2D),
    ("exec",0x2E),
    ("repeat",0x2F),
    ("nil",0x30),
    ("append",0x31),
    ("prepend",0x32),
    ("index",0x33),
    ("put",0x34),
    ("insert",0x35),
    ("range",0x36),
    ("len",0x37),
    ("reverse",0x38),
])

const ItemType = Union{BigInt,Vector{BigInt}}
mind = Dict{ItemType,ItemType}()
stack = Vector{ItemType}()
insstack = Stack{UInt8}()
stringtovector(src::String) = map(j->get(codepoints,j,0x3F),String.(split(src; keepempty = false)))
function runesolang(src::Vector{UInt8})
    for x in reverse(src)
        push!(insstack,x)
    end
    while !isempty(insstack)
        ins = pop!(insstack)
        if ins == 0x0E # #
            number = 0
            neg = big(1)
            if first(insstack) == 0x0F # -
                neg = big(-1)
                pop!(insstack)
            end
            while 0x10<=first(insstack)<=0x1F
                number *= 0x10
                number += pop!(insstack)-0x10
            end
            push!(stack,number*neg)
        elseif ins == 0x2C # [
            nest = 1
            array = Vector{UInt8}()
            while true
                c = pop!(insstack)
                if c == 0x2C nest+=1
                elseif c == 0x2D nest-=1
                end
                if nest == 0 break end
                push!(array,c)
            end
            push!(stack,big.(array))
        elseif ins == 0x2D # ]
            error("Unmatched ']'")
        elseif ins == 0x0F # -
            push!(stack,-pop!(stack))
        elseif 0x10<=ins<=0x1F
            push!(stack,pop!(stack)*(ins-0x10))
        elseif ins == 0x00 # pop
            pop!(stack)
        elseif ins == 0x01 # dup
            push!(stack,first(stack))
        elseif ins == 0x02 # flip
            a = pop!(stack)
            b = pop!(stack)
            push!(stack,a)
            push!(stack,b)
        elseif ins == 0x03 # bring
            depth::BigInt = length(stack)-pop!(stack)
            result = popat!(stack,depth)
            push!(stack,result)
        elseif ins == 0x04 # if
            a::BigInt = pop!(stack)
            if a != 0
                pop!(stack)
            else
                b = pop!(stack)
                pop!(stack)
                push!(stack,b)
            end
        elseif ins == 0x05 # set
            a = pop!(stack)
            b = pop!(stack)
            mind[b] = a
        elseif ins == 0x06 # get
            push!(stack,mind[pop!(stack)])
        elseif ins == 0x07 # input
            push!(stack,read(stdin,1)[1])
        elseif ins == 0x08 # inputstr
            push!(stack,readline())
        elseif ins == 0x09 # output
            a = pop!(stack)
            if a isa BigInt
                println(a)
            else
                print(String(Vector{UInt8}(a)))
            end
        elseif ins == 0x0A # and
            push!(stack,(pop(stack)!=0)&&(pop(stack)!=0))
        elseif ins == 0x0B # or
            push!(stack,(pop(stack)!=0)||(pop(stack)!=0))
        elseif ins == 0x0C # not
            push!(stack,(pop(stack)==0))
        elseif ins == 0x0D # bool
            push!(stack,(pop(stack)!=0))
        elseif 0x20 <= ins <= 0x25 # add sub mul div mod
            a = pop!(stack)
            b = pop!(stack)
            if ins == 0x20
                push!(stack,b+a)
            elseif ins == 0x21
                push!(stack,b-a)
            elseif ins == 0x22
                push!(stack,b*a)
            elseif ins == 0x23
                push!(stack,div(b,a,RoundDown))
            elseif ins == 0x24
                push!(stack,rem(b,a,RoundDown))
            end
        elseif ins == 0x26
            a = pop!(stack)
            b = pop!(stack)
            push!(div(b,a,RoundDown))
            push!(rem(b,a,RoundDown))
        elseif 0x27 <= ins <= 0x2B # gt lt eq ge le ne
            a = pop!(stack)
            b = pop!(stack)
            return ([>,<,==,>=,<=,!=][ins-0x27])(a,b)
        elseif ins == 0x2E # exec
            for x in reverse(pop!(stack))
                push!(insstack,x)
            end
        elseif ins == 0x2F # repeat
            a = pop!(stack)
            f = reverse(pop!(stack))
            for _ in 1:a
                for x in f
                    push!(insstack,x)
                end
            end
        elseif ins == 0x30 # nil
            push!(stack,Vector{BigInt}())
        elseif ins == 0x31 # append
            a = pop!(stack)
            b = pop!(stack)
            push!(stack,append!(b,a))
        elseif ins == 0x32 # prepend
            a = pop!(stack)
            b = pop!(stack)
            push!(stack,prepend!(b,a))
        elseif ins == 0x33 # index
            a = pop!(stack)+1
            push!(first(stack)[a])
        elseif ins == 0x34 # put
            a = pop!(stack)
            b = pop!(stack)+1
            c = pop!(stack)
            c[b]=a # chess battle advanced
            push!(stack,c)
        elseif ins == 0x35 # insert
            a = pop!(stack)
            b = pop!(stack)+1
            c = pop!(stack)
            insert!(c,b,a) # chess battle advanced
            push!(stack,c)
        elseif ins == 0x36 # range
            a = pop!(stack)+1
            b = pop!(stack)+1
            c = pop!(stack)
            push!(stack,c[b:a]) # why is there so much cba
        elseif ins == 0x37 # len
            push!(stack,length(pop!(stack)))
        elseif ins == 0x38 # reverse
            push!(stack,reverse(pop!(stack)))
        else
            error("Unknown instruction $(ins)")
        end
    end
    return stack
end
println(runesolang(stringtovector(String(read(ARGS[1])))))
#runesolang([0x2C,0x0E,0x14,0x11,0x09,0x01,0x2E,0x2D,0x01,0x2E])
# SCREAM! AAAAAAAAAAAAAAA
