-- Seed: 16666776575843273770,14900487057628503029

entity nurwvzlh is
  port (l : linkage integer; hkoo : out time; rknzmgf : in time);
end nurwvzlh;

architecture oicwbnyp of nurwvzlh is
  
begin
  -- Single-driven assignments
  hkoo <= 2#1_0_1_1# fs;
end oicwbnyp;

library ieee;
use ieee.std_logic_1164.all;

entity azbx is
  port (kle : buffer std_logic_vector(2 to 3); gtxuklmu : in real; cbcprpdc : out std_logic_vector(3 downto 1); vhnwxdv : in std_logic);
end azbx;

architecture mhmr of azbx is
  signal i : integer;
  signal tzpguawqt : time;
  signal ftktse : integer;
  signal telbmvj : time;
  signal x : time;
  signal zyrse : integer;
begin
  vflsehsew : entity work.nurwvzlh
    port map (l => zyrse, hkoo => x, rknzmgf => telbmvj);
  xbph : entity work.nurwvzlh
    port map (l => ftktse, hkoo => telbmvj, rknzmgf => tzpguawqt);
  nyhnaycm : entity work.nurwvzlh
    port map (l => i, hkoo => tzpguawqt, rknzmgf => telbmvj);
end mhmr;

library ieee;
use ieee.std_logic_1164.all;

entity gliszkfbmy is
  port (hfhyvmnk : out std_logic_vector(2 downto 3));
end gliszkfbmy;

library ieee;
use ieee.std_logic_1164.all;

architecture oypmnulaf of gliszkfbmy is
  signal wiwbni : std_logic;
  signal cvcdkaimvj : std_logic_vector(3 downto 1);
  signal jmm : real;
  signal rrzk : std_logic_vector(2 to 3);
  signal qhvfimfq : time;
  signal ldiepinnr : time;
  signal klkne : integer;
begin
  daxmq : entity work.nurwvzlh
    port map (l => klkne, hkoo => ldiepinnr, rknzmgf => qhvfimfq);
  icevuzri : entity work.azbx
    port map (kle => rrzk, gtxuklmu => jmm, cbcprpdc => cvcdkaimvj, vhnwxdv => wiwbni);
  cgbhegfxls : entity work.azbx
    port map (kle => rrzk, gtxuklmu => jmm, cbcprpdc => cvcdkaimvj, vhnwxdv => wiwbni);
  
  -- Single-driven assignments
  qhvfimfq <= ldiepinnr;
  jmm <= jmm;
  
  -- Multi-driven assignments
  hfhyvmnk <= (others => '0');
  hfhyvmnk <= (others => '0');
  hfhyvmnk <= "";
end oypmnulaf;



-- Seed after: 15092673189397542732,14900487057628503029
