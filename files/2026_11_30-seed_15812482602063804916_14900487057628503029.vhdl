-- Seed: 15812482602063804916,14900487057628503029

entity eznsmddw is
  port (jvqhsejwp : in severity_level; avhzpgx : buffer time; ygwgjw : out integer; sssx : out integer);
end eznsmddw;

architecture kzvceek of eznsmddw is
  
begin
  -- Single-driven assignments
  sssx <= 21323;
  ygwgjw <= sssx;
  avhzpgx <= 2#001# ms;
end kzvceek;

library ieee;
use ieee.std_logic_1164.all;

entity k is
  port (ext : inout std_logic_vector(2 downto 3));
end k;

architecture y of k is
  signal w : integer;
  signal svwjbm : integer;
  signal l : time;
  signal gjinhbibj : integer;
  signal wafykmwm : integer;
  signal tnsunohywr : time;
  signal lavpx : integer;
  signal ohq : integer;
  signal iyv : time;
  signal g : severity_level;
begin
  r : entity work.eznsmddw
    port map (jvqhsejwp => g, avhzpgx => iyv, ygwgjw => ohq, sssx => lavpx);
  pzxwr : entity work.eznsmddw
    port map (jvqhsejwp => g, avhzpgx => tnsunohywr, ygwgjw => wafykmwm, sssx => gjinhbibj);
  xmgpfuhot : entity work.eznsmddw
    port map (jvqhsejwp => g, avhzpgx => l, ygwgjw => svwjbm, sssx => w);
  
  -- Multi-driven assignments
  ext <= ext;
end y;



-- Seed after: 3605952700066639585,14900487057628503029
