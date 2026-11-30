-- Seed: 5983630301622232545,7238686350823622105

entity gbdd is
  port (jn : linkage bit_vector(0 to 1); ghwpbmun : linkage boolean_vector(3 downto 4); e : buffer bit; czblllos : out integer);
end gbdd;

architecture x of gbdd is
  
begin
  -- Single-driven assignments
  czblllos <= 2#1001#;
  e <= '1';
end x;

library ieee;
use ieee.std_logic_1164.all;

entity ieuf is
  port (zsp : inout std_logic_vector(3 to 2); rqil : inout std_logic_vector(3 to 4); nxndzelomj : in real);
end ieuf;

architecture iequhcf of ieuf is
  
begin
  -- Multi-driven assignments
  zsp <= zsp;
end iequhcf;

entity zqzilcfrlk is
  port (dn : in boolean; moazmys : inout string(4 to 3); q : inout severity_level);
end zqzilcfrlk;

architecture opjn of zqzilcfrlk is
  signal xb : integer;
  signal loh : bit;
  signal alf : boolean_vector(3 downto 4);
  signal lxubj : bit_vector(0 to 1);
  signal tnpjhy : integer;
  signal gyikon : bit;
  signal pjdahzs : boolean_vector(3 downto 4);
  signal habmzf : bit_vector(0 to 1);
  signal n : integer;
  signal sxxcfqusf : bit;
  signal mmun : boolean_vector(3 downto 4);
  signal nge : bit_vector(0 to 1);
  signal urmnxevfb : integer;
  signal gg : bit;
  signal xkfazngcaf : boolean_vector(3 downto 4);
  signal facvpqgkyu : bit_vector(0 to 1);
begin
  thttmhh : entity work.gbdd
    port map (jn => facvpqgkyu, ghwpbmun => xkfazngcaf, e => gg, czblllos => urmnxevfb);
  sro : entity work.gbdd
    port map (jn => nge, ghwpbmun => mmun, e => sxxcfqusf, czblllos => n);
  bcy : entity work.gbdd
    port map (jn => habmzf, ghwpbmun => pjdahzs, e => gyikon, czblllos => tnpjhy);
  vjtbkpz : entity work.gbdd
    port map (jn => lxubj, ghwpbmun => alf, e => loh, czblllos => xb);
  
  -- Single-driven assignments
  q <= q;
  moazmys <= "";
end opjn;



-- Seed after: 7528027443188676734,7238686350823622105
