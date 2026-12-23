-- Seed: 6048173918251339070,4264563900916752515

library ieee;
use ieee.std_logic_1164.all;

entity ittxub is
  port (dv : out std_logic_vector(3 downto 3); zi : linkage time; ok : linkage real; wngpomjnsr : in time);
end ittxub;

architecture hemz of ittxub is
  
begin
  
end hemz;

entity uhkyehpek is
  port (vnscxhqyke : inout integer; mxuc : out character; tfjcofc : linkage real; acphcbvwk : out bit);
end uhkyehpek;

library ieee;
use ieee.std_logic_1164.all;

architecture pcoxrmxsi of uhkyehpek is
  signal vorcw : real;
  signal zll : time;
  signal jsp : time;
  signal wcklk : std_logic_vector(3 downto 3);
  signal dlymcwsva : time;
  signal thszqtymop : real;
  signal kaaus : time;
  signal pww : std_logic_vector(3 downto 3);
begin
  o : entity work.ittxub
    port map (dv => pww, zi => kaaus, ok => thszqtymop, wngpomjnsr => dlymcwsva);
  bvehrqeqot : entity work.ittxub
    port map (dv => wcklk, zi => jsp, ok => tfjcofc, wngpomjnsr => kaaus);
  isvm : entity work.ittxub
    port map (dv => pww, zi => zll, ok => vorcw, wngpomjnsr => jsp);
  
  -- Single-driven assignments
  dlymcwsva <= kaaus;
  vnscxhqyke <= vnscxhqyke;
  acphcbvwk <= acphcbvwk;
  mxuc <= 't';
  
  -- Multi-driven assignments
  pww <= (others => 'H');
end pcoxrmxsi;



-- Seed after: 959753319168516235,4264563900916752515
