-- Seed: 14733289551435984237,13336116871805595947

library ieee;
use ieee.std_logic_1164.all;

entity ppxvmwn is
  port (ktizoln : inout real_vector(1 downto 3); ujfhm : linkage std_logic);
end ppxvmwn;

architecture geny of ppxvmwn is
  
begin
  -- Single-driven assignments
  ktizoln <= (others => 0.0);
end geny;

entity yubllw is
  port (wyxgswvkfz : inout bit; orhpn : linkage integer_vector(4 to 2));
end yubllw;

library ieee;
use ieee.std_logic_1164.all;

architecture ouvvkjmwvu of yubllw is
  signal pvhbpzeuyd : real_vector(1 downto 3);
  signal sl : real_vector(1 downto 3);
  signal czqjedivk : std_logic;
  signal oscpfdr : real_vector(1 downto 3);
begin
  vbanv : entity work.ppxvmwn
    port map (ktizoln => oscpfdr, ujfhm => czqjedivk);
  nk : entity work.ppxvmwn
    port map (ktizoln => sl, ujfhm => czqjedivk);
  eatzkhr : entity work.ppxvmwn
    port map (ktizoln => pvhbpzeuyd, ujfhm => czqjedivk);
  
  -- Single-driven assignments
  wyxgswvkfz <= '0';
end ouvvkjmwvu;

library ieee;
use ieee.std_logic_1164.all;

entity ylqtxmoe is
  port (uwixil : out std_logic);
end ylqtxmoe;

library ieee;
use ieee.std_logic_1164.all;

architecture behrqd of ylqtxmoe is
  signal ctzwose : std_logic;
  signal jueny : real_vector(1 downto 3);
  signal kcxwxvmx : integer_vector(4 to 2);
  signal rfwj : bit;
begin
  r : entity work.yubllw
    port map (wyxgswvkfz => rfwj, orhpn => kcxwxvmx);
  h : entity work.ppxvmwn
    port map (ktizoln => jueny, ujfhm => ctzwose);
  
  -- Multi-driven assignments
  uwixil <= uwixil;
  ctzwose <= uwixil;
  uwixil <= uwixil;
end behrqd;



-- Seed after: 6103861917297529239,13336116871805595947
