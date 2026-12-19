-- Seed: 158983531576637202,1238525327552258959

library ieee;
use ieee.std_logic_1164.all;

entity xyx is
  port (ujvdf : in std_logic_vector(1 to 1); ziuftat : buffer time; uzhtepihms : buffer boolean_vector(3 to 1); kjiuh : out bit_vector(0 downto 4));
end xyx;

architecture mmhwlm of xyx is
  
begin
  -- Single-driven assignments
  kjiuh <= kjiuh;
  uzhtepihms <= (others => TRUE);
  ziuftat <= ziuftat;
end mmhwlm;

library ieee;
use ieee.std_logic_1164.all;

entity kk is
  port (juqbnm : inout std_logic; itbutbz : in std_logic_vector(3 downto 1); rvudbrdl : buffer std_logic_vector(1 to 1));
end kk;

library ieee;
use ieee.std_logic_1164.all;

architecture my of kk is
  signal akuhuiqxa : bit_vector(0 downto 4);
  signal nazk : boolean_vector(3 to 1);
  signal q : time;
  signal sdwnabq : bit_vector(0 downto 4);
  signal tidau : boolean_vector(3 to 1);
  signal qrgbtdm : time;
  signal dczfa : std_logic_vector(1 to 1);
  signal xphg : bit_vector(0 downto 4);
  signal qwrwpkb : boolean_vector(3 to 1);
  signal kbsgw : time;
  signal djeikqrsy : std_logic_vector(1 to 1);
begin
  zcdbud : entity work.xyx
    port map (ujvdf => djeikqrsy, ziuftat => kbsgw, uzhtepihms => qwrwpkb, kjiuh => xphg);
  zuzpqzjnw : entity work.xyx
    port map (ujvdf => dczfa, ziuftat => qrgbtdm, uzhtepihms => tidau, kjiuh => sdwnabq);
  gxlmcn : entity work.xyx
    port map (ujvdf => rvudbrdl, ziuftat => q, uzhtepihms => nazk, kjiuh => akuhuiqxa);
  
  -- Multi-driven assignments
  djeikqrsy <= dczfa;
end my;



-- Seed after: 10138929715273506009,1238525327552258959
