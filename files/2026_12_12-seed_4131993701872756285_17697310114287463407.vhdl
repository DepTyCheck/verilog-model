-- Seed: 4131993701872756285,17697310114287463407

library ieee;
use ieee.std_logic_1164.all;

entity im is
  port (rdizmnkim : out time_vector(0 to 1); hebnh : buffer std_logic; y : inout boolean; jwmegohid : in time_vector(2 downto 2));
end im;

architecture wpxedkapqy of im is
  
begin
  -- Single-driven assignments
  y <= y;
  rdizmnkim <= rdizmnkim;
  
  -- Multi-driven assignments
  hebnh <= hebnh;
end wpxedkapqy;

library ieee;
use ieee.std_logic_1164.all;

entity vhhxwcwmo is
  port (wodezzuneu : in std_logic_vector(2 to 4));
end vhhxwcwmo;

library ieee;
use ieee.std_logic_1164.all;

architecture gqwve of vhhxwcwmo is
  signal ttomkkpiso : boolean;
  signal p : std_logic;
  signal ontlnxw : time_vector(0 to 1);
  signal wr : time_vector(2 downto 2);
  signal d : boolean;
  signal zvmvhnwrx : time_vector(0 to 1);
  signal iyilncxc : time_vector(2 downto 2);
  signal euzsah : boolean;
  signal onok : std_logic;
  signal jhtcx : time_vector(0 to 1);
begin
  quxwkxj : entity work.im
    port map (rdizmnkim => jhtcx, hebnh => onok, y => euzsah, jwmegohid => iyilncxc);
  lh : entity work.im
    port map (rdizmnkim => zvmvhnwrx, hebnh => onok, y => d, jwmegohid => wr);
  bmkdbhcgod : entity work.im
    port map (rdizmnkim => ontlnxw, hebnh => p, y => ttomkkpiso, jwmegohid => iyilncxc);
  
  -- Single-driven assignments
  iyilncxc <= (others => 16#4# us);
  wr <= iyilncxc;
end gqwve;

library ieee;
use ieee.std_logic_1164.all;

entity tsy is
  port (rtifotp : buffer std_logic_vector(1 downto 2); ydrcisdqy : in integer_vector(2 to 0));
end tsy;

library ieee;
use ieee.std_logic_1164.all;

architecture dwqkg of tsy is
  signal ygoebqsd : time_vector(2 downto 2);
  signal jqo : boolean;
  signal qohhu : time_vector(0 to 1);
  signal kmqvg : time_vector(2 downto 2);
  signal jqdrah : boolean;
  signal xtktmahf : std_logic;
  signal lqeh : time_vector(0 to 1);
  signal lnppfjq : std_logic_vector(2 to 4);
begin
  nwew : entity work.vhhxwcwmo
    port map (wodezzuneu => lnppfjq);
  tshev : entity work.im
    port map (rdizmnkim => lqeh, hebnh => xtktmahf, y => jqdrah, jwmegohid => kmqvg);
  sc : entity work.vhhxwcwmo
    port map (wodezzuneu => lnppfjq);
  bgdiwxfs : entity work.im
    port map (rdizmnkim => qohhu, hebnh => xtktmahf, y => jqo, jwmegohid => ygoebqsd);
  
  -- Single-driven assignments
  kmqvg <= kmqvg;
  ygoebqsd <= ygoebqsd;
end dwqkg;



-- Seed after: 1029630220382302475,17697310114287463407
