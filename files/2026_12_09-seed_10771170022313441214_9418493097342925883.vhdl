-- Seed: 10771170022313441214,9418493097342925883

library ieee;
use ieee.std_logic_1164.all;

entity o is
  port (g : out real; ahnxrvcwfc : buffer std_logic_vector(1 downto 0); ahrg : buffer integer; jwyyfh : in integer);
end o;

architecture bzq of o is
  
begin
  -- Single-driven assignments
  ahrg <= 3_4_1;
  g <= 8#264.70476#;
  
  -- Multi-driven assignments
  ahnxrvcwfc <= ahnxrvcwfc;
  ahnxrvcwfc <= ahnxrvcwfc;
end bzq;

entity pcqvojiuh is
  port (fvxd : buffer integer; aqfrctaq : buffer string(1 downto 3); nyoqrxoik : out real; lopwn : buffer real);
end pcqvojiuh;

library ieee;
use ieee.std_logic_1164.all;

architecture yqzzzbukn of pcqvojiuh is
  signal neqeg : integer;
  signal lfrnnpn : std_logic_vector(1 downto 0);
  signal zvnz : integer;
  signal rz : integer;
  signal kgyjnewx : std_logic_vector(1 downto 0);
  signal tykci : real;
  signal pddb : std_logic_vector(1 downto 0);
  signal d : real;
begin
  aracfiip : entity work.o
    port map (g => d, ahnxrvcwfc => pddb, ahrg => fvxd, jwyyfh => fvxd);
  igokyf : entity work.o
    port map (g => tykci, ahnxrvcwfc => kgyjnewx, ahrg => rz, jwyyfh => zvnz);
  ulo : entity work.o
    port map (g => lopwn, ahnxrvcwfc => lfrnnpn, ahrg => zvnz, jwyyfh => neqeg);
  
  -- Single-driven assignments
  neqeg <= fvxd;
  
  -- Multi-driven assignments
  pddb <= lfrnnpn;
  kgyjnewx <= ('H', '-');
  pddb <= "XL";
end yqzzzbukn;



-- Seed after: 11979020106003148615,9418493097342925883
