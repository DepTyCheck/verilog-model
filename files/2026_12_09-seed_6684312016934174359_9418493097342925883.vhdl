-- Seed: 6684312016934174359,9418493097342925883

library ieee;
use ieee.std_logic_1164.all;

entity jey is
  port (eccz : buffer character; wlcouqbcj : in real; pzssvbckn : buffer std_logic_vector(4 to 2); vk : out bit_vector(3 to 0));
end jey;

architecture hcvjxc of jey is
  
begin
  -- Multi-driven assignments
  pzssvbckn <= pzssvbckn;
  pzssvbckn <= "";
end hcvjxc;

entity mbgvyxzlsn is
  port (g : buffer time; dkwcmpr : linkage integer);
end mbgvyxzlsn;

library ieee;
use ieee.std_logic_1164.all;

architecture ohoj of mbgvyxzlsn is
  signal pgjb : bit_vector(3 to 0);
  signal kkpxk : std_logic_vector(4 to 2);
  signal dsbz : character;
  signal uccygwlr : bit_vector(3 to 0);
  signal vt : character;
  signal byescabbl : bit_vector(3 to 0);
  signal ppwo : std_logic_vector(4 to 2);
  signal kv : real;
  signal leqagwk : character;
begin
  mnmdnj : entity work.jey
    port map (eccz => leqagwk, wlcouqbcj => kv, pzssvbckn => ppwo, vk => byescabbl);
  zorlb : entity work.jey
    port map (eccz => vt, wlcouqbcj => kv, pzssvbckn => ppwo, vk => uccygwlr);
  hthjnmw : entity work.jey
    port map (eccz => dsbz, wlcouqbcj => kv, pzssvbckn => kkpxk, vk => pgjb);
  
  -- Single-driven assignments
  g <= 424.1320 us;
  kv <= 244.04;
  
  -- Multi-driven assignments
  ppwo <= ppwo;
  ppwo <= "";
  ppwo <= "";
end ohoj;

entity jvdio is
  port (ewifbleic : buffer real);
end jvdio;

library ieee;
use ieee.std_logic_1164.all;

architecture ghzrkp of jvdio is
  signal pgp : bit_vector(3 to 0);
  signal cdisakvp : std_logic_vector(4 to 2);
  signal jiz : real;
  signal nfosv : character;
begin
  wlnis : entity work.jey
    port map (eccz => nfosv, wlcouqbcj => jiz, pzssvbckn => cdisakvp, vk => pgp);
  
  -- Single-driven assignments
  ewifbleic <= jiz;
  jiz <= 8#215.0_2#;
end ghzrkp;

entity s is
  port (lqco : in bit; fkgywn : linkage severity_level);
end s;

library ieee;
use ieee.std_logic_1164.all;

architecture m of s is
  signal mrj : bit_vector(3 to 0);
  signal wbahptoutk : std_logic_vector(4 to 2);
  signal veyopwsh : character;
  signal wqqgbp : real;
  signal vkhma : integer;
  signal zemmvhf : time;
begin
  vdndklk : entity work.mbgvyxzlsn
    port map (g => zemmvhf, dkwcmpr => vkhma);
  bpzwswh : entity work.jvdio
    port map (ewifbleic => wqqgbp);
  rdtjs : entity work.jey
    port map (eccz => veyopwsh, wlcouqbcj => wqqgbp, pzssvbckn => wbahptoutk, vk => mrj);
end m;



-- Seed after: 15142906011010736374,9418493097342925883
