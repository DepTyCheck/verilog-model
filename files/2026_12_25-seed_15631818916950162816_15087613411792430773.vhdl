-- Seed: 15631818916950162816,15087613411792430773

library ieee;
use ieee.std_logic_1164.all;

entity a is
  port (imagiskaw : linkage time; dlhd : buffer real_vector(1 downto 2); wdvjnpwtr : inout std_logic_vector(3 downto 3));
end a;

architecture ajep of a is
  
begin
  -- Single-driven assignments
  dlhd <= dlhd;
end ajep;

entity oguqdnnrmp is
  port (sjfjjrx : linkage integer; ladqnepz : buffer boolean);
end oguqdnnrmp;

library ieee;
use ieee.std_logic_1164.all;

architecture ebu of oguqdnnrmp is
  signal fdgssqob : std_logic_vector(3 downto 3);
  signal ccaaxzlffc : real_vector(1 downto 2);
  signal qqn : time;
  signal owly : std_logic_vector(3 downto 3);
  signal nncufbjvpr : real_vector(1 downto 2);
  signal fyachlwm : time;
  signal aepjmydn : std_logic_vector(3 downto 3);
  signal zeg : real_vector(1 downto 2);
  signal jclpnv : time;
begin
  ufgj : entity work.a
    port map (imagiskaw => jclpnv, dlhd => zeg, wdvjnpwtr => aepjmydn);
  xbcwyof : entity work.a
    port map (imagiskaw => fyachlwm, dlhd => nncufbjvpr, wdvjnpwtr => owly);
  icgqexyi : entity work.a
    port map (imagiskaw => qqn, dlhd => ccaaxzlffc, wdvjnpwtr => fdgssqob);
  
  -- Single-driven assignments
  ladqnepz <= TRUE;
  
  -- Multi-driven assignments
  owly <= (others => 'U');
  owly <= aepjmydn;
  owly <= "L";
  aepjmydn <= aepjmydn;
end ebu;

entity tioa is
  port (cckqzcqcf : inout time; begqtkklzh : linkage time);
end tioa;

library ieee;
use ieee.std_logic_1164.all;

architecture ldsyvmmwfr of tioa is
  signal wmvuxjn : std_logic_vector(3 downto 3);
  signal oww : real_vector(1 downto 2);
  signal lasuthuho : std_logic_vector(3 downto 3);
  signal jqudue : real_vector(1 downto 2);
  signal frvdwi : time;
  signal tvfuzscyl : std_logic_vector(3 downto 3);
  signal uuvqkjxoi : real_vector(1 downto 2);
  signal hacgtrtn : time;
  signal nilgpspe : boolean;
  signal dlnyvkfrpf : integer;
begin
  uzsuymwva : entity work.oguqdnnrmp
    port map (sjfjjrx => dlnyvkfrpf, ladqnepz => nilgpspe);
  p : entity work.a
    port map (imagiskaw => hacgtrtn, dlhd => uuvqkjxoi, wdvjnpwtr => tvfuzscyl);
  ncpz : entity work.a
    port map (imagiskaw => frvdwi, dlhd => jqudue, wdvjnpwtr => lasuthuho);
  zflzrdvk : entity work.a
    port map (imagiskaw => cckqzcqcf, dlhd => oww, wdvjnpwtr => wmvuxjn);
  
  -- Multi-driven assignments
  tvfuzscyl <= (others => 'X');
  tvfuzscyl <= "W";
  lasuthuho <= tvfuzscyl;
end ldsyvmmwfr;



-- Seed after: 9813456812449735298,15087613411792430773
