-- Seed: 9948814786435031452,17697310114287463407

entity vjylskwwnq is
  port (crjxdbu : in time);
end vjylskwwnq;

architecture vwadsfrwi of vjylskwwnq is
  
begin
  
end vwadsfrwi;

entity yjb is
  port (ntrkkeeuxh : inout bit_vector(4 to 1); llqcq : buffer time; vdkxs : buffer time);
end yjb;

architecture ojcikqna of yjb is
  
begin
  -- Single-driven assignments
  vdkxs <= vdkxs;
  ntrkkeeuxh <= (others => '0');
  llqcq <= 8#275.3# ns;
end ojcikqna;

library ieee;
use ieee.std_logic_1164.all;

entity nrgawqjf is
  port (sk : buffer std_logic_vector(4 to 3); xgjw : in character; xufaj : in integer; cslybimyk : in boolean);
end nrgawqjf;

architecture a of nrgawqjf is
  signal pfxuvijgbw : time;
  signal m : time;
  signal laex : time;
  signal wro : bit_vector(4 to 1);
begin
  i : entity work.yjb
    port map (ntrkkeeuxh => wro, llqcq => laex, vdkxs => m);
  txu : entity work.vjylskwwnq
    port map (crjxdbu => pfxuvijgbw);
  
  -- Single-driven assignments
  pfxuvijgbw <= laex;
end a;



-- Seed after: 60650574975158399,17697310114287463407
