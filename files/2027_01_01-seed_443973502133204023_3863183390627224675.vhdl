-- Seed: 443973502133204023,3863183390627224675

entity us is
  port (yzjgmhqas : linkage real);
end us;

architecture rpgvgeyi of us is
  
begin
  
end rpgvgeyi;

library ieee;
use ieee.std_logic_1164.all;

entity ajuwenrvg is
  port (ul : linkage std_logic_vector(0 to 4); squecvym : inout time; ojkwc : linkage std_logic_vector(3 to 0));
end ajuwenrvg;

architecture pexjj of ajuwenrvg is
  
begin
  -- Single-driven assignments
  squecvym <= 12 ps;
end pexjj;

library ieee;
use ieee.std_logic_1164.all;

entity a is
  port (mo : in std_logic; u : buffer time; pdtritm : out time);
end a;

library ieee;
use ieee.std_logic_1164.all;

architecture zdu of a is
  signal comnlioa : real;
  signal omgy : time;
  signal bvwbjaep : real;
  signal vo : std_logic_vector(3 to 0);
  signal iwwlje : time;
  signal cck : std_logic_vector(0 to 4);
begin
  zphtdj : entity work.ajuwenrvg
    port map (ul => cck, squecvym => iwwlje, ojkwc => vo);
  tl : entity work.us
    port map (yzjgmhqas => bvwbjaep);
  vkjdfewdjy : entity work.ajuwenrvg
    port map (ul => cck, squecvym => omgy, ojkwc => vo);
  fgbnw : entity work.us
    port map (yzjgmhqas => comnlioa);
  
  -- Single-driven assignments
  pdtritm <= 002 ms;
  u <= iwwlje;
  
  -- Multi-driven assignments
  cck <= "Z0W11";
  cck <= cck;
end zdu;



-- Seed after: 7931107874500164106,3863183390627224675
