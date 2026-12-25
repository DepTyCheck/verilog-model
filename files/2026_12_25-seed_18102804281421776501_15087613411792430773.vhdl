-- Seed: 18102804281421776501,15087613411792430773

entity ut is
  port (mbj : in character; fkcqollocc : linkage real);
end ut;

architecture qlpqjq of ut is
  
begin
  
end qlpqjq;

entity ldshle is
  port (m : linkage real; epgciiz : inout real; gowpeose : inout time; da : out bit);
end ldshle;

architecture cuc of ldshle is
  signal cpnvwnl : character;
  signal bjcq : character;
begin
  olhy : entity work.ut
    port map (mbj => bjcq, fkcqollocc => epgciiz);
  jxkuag : entity work.ut
    port map (mbj => cpnvwnl, fkcqollocc => m);
  
  -- Single-driven assignments
  cpnvwnl <= 'e';
  da <= '0';
  bjcq <= 'm';
end cuc;

library ieee;
use ieee.std_logic_1164.all;

entity cjjhtxcvm is
  port (iezhdekx : in real; sknajfy : buffer boolean_vector(1 to 3); zrxomblip : linkage std_logic_vector(2 to 4); ojdenkuayo : linkage std_logic);
end cjjhtxcvm;

architecture xsrp of cjjhtxcvm is
  signal cipcijn : bit;
  signal otijxfkgt : time;
  signal bbqxp : real;
  signal ikeab : real;
begin
  kesivgee : entity work.ldshle
    port map (m => ikeab, epgciiz => bbqxp, gowpeose => otijxfkgt, da => cipcijn);
  
  -- Single-driven assignments
  sknajfy <= (TRUE, TRUE, TRUE);
end xsrp;



-- Seed after: 16615615121767782615,15087613411792430773
