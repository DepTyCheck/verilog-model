-- Seed: 8604725247361400585,15332573895350793837

entity tsfl is
  port (p : out time; axhnvcswx : out real);
end tsfl;

architecture mcwfnizv of tsfl is
  
begin
  
end mcwfnizv;

library ieee;
use ieee.std_logic_1164.all;

entity untlgz is
  port (tppfuyef : in real; vu : buffer std_logic; eavqidkg : inout real; ucm : out time);
end untlgz;

architecture kqovwmomyp of untlgz is
  signal fm : real;
  signal yzofwadp : time;
  signal exqivkmjc : real;
  signal uzzptxtzue : time;
  signal ghjeqch : real;
  signal lcee : time;
begin
  tjnftm : entity work.tsfl
    port map (p => lcee, axhnvcswx => ghjeqch);
  fgchbk : entity work.tsfl
    port map (p => uzzptxtzue, axhnvcswx => exqivkmjc);
  e : entity work.tsfl
    port map (p => yzofwadp, axhnvcswx => fm);
  byg : entity work.tsfl
    port map (p => ucm, axhnvcswx => eavqidkg);
end kqovwmomyp;

entity egrfyev is
  port (nehrjveozd : linkage time);
end egrfyev;

library ieee;
use ieee.std_logic_1164.all;

architecture jdakwojhm of egrfyev is
  signal z : time;
  signal m : time;
  signal cydbrd : real;
  signal stgyyvbcd : std_logic;
  signal uslweeek : real;
  signal uwbbldgpa : real;
  signal dbobqblik : time;
begin
  jd : entity work.tsfl
    port map (p => dbobqblik, axhnvcswx => uwbbldgpa);
  o : entity work.untlgz
    port map (tppfuyef => uslweeek, vu => stgyyvbcd, eavqidkg => cydbrd, ucm => m);
  xsabcqpvcb : entity work.tsfl
    port map (p => z, axhnvcswx => uslweeek);
end jdakwojhm;

library ieee;
use ieee.std_logic_1164.all;

entity vket is
  port (wnjmsnxw : in time; bjbmfzzo : buffer time; ndgonsfpnl : inout std_logic_vector(1 downto 0); xsxyjzajp : inout integer);
end vket;

architecture uszqfnnny of vket is
  signal mkptpucp : time;
begin
  hbogrcxkjp : entity work.egrfyev
    port map (nehrjveozd => mkptpucp);
  
  -- Single-driven assignments
  xsxyjzajp <= xsxyjzajp;
  bjbmfzzo <= bjbmfzzo;
end uszqfnnny;



-- Seed after: 8964539525484208937,15332573895350793837
