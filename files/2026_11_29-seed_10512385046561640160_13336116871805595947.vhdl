-- Seed: 10512385046561640160,13336116871805595947

library ieee;
use ieee.std_logic_1164.all;

entity kvyorjmun is
  port (fyycj : inout std_logic; ctdtwbzs : inout boolean);
end kvyorjmun;

architecture qy of kvyorjmun is
  
begin
  -- Single-driven assignments
  ctdtwbzs <= FALSE;
  
  -- Multi-driven assignments
  fyycj <= fyycj;
  fyycj <= 'U';
  fyycj <= fyycj;
  fyycj <= fyycj;
end qy;

entity gggbh is
  port (tqu : out time_vector(1 downto 3));
end gggbh;

library ieee;
use ieee.std_logic_1164.all;

architecture syhjea of gggbh is
  signal vnfa : boolean;
  signal gvpt : std_logic;
  signal hmb : boolean;
  signal fe : boolean;
  signal m : std_logic;
begin
  haiviuewme : entity work.kvyorjmun
    port map (fyycj => m, ctdtwbzs => fe);
  dfzvda : entity work.kvyorjmun
    port map (fyycj => m, ctdtwbzs => hmb);
  g : entity work.kvyorjmun
    port map (fyycj => gvpt, ctdtwbzs => vnfa);
  
  -- Single-driven assignments
  tqu <= tqu;
  
  -- Multi-driven assignments
  m <= gvpt;
  m <= '0';
  m <= m;
end syhjea;

library ieee;
use ieee.std_logic_1164.all;

entity rimpuaua is
  port (epqygwueud : in bit; s : buffer std_logic_vector(4 to 4); wcrcu : out bit; zihieoxsp : out bit);
end rimpuaua;

library ieee;
use ieee.std_logic_1164.all;

architecture a of rimpuaua is
  signal xa : boolean;
  signal tnhxnjzf : std_logic;
  signal lavjkm : time_vector(1 downto 3);
  signal oyhrrfcol : time_vector(1 downto 3);
  signal gytnjyompc : time_vector(1 downto 3);
begin
  cpcbx : entity work.gggbh
    port map (tqu => gytnjyompc);
  ciqozch : entity work.gggbh
    port map (tqu => oyhrrfcol);
  aprcacuas : entity work.gggbh
    port map (tqu => lavjkm);
  krxm : entity work.kvyorjmun
    port map (fyycj => tnhxnjzf, ctdtwbzs => xa);
  
  -- Single-driven assignments
  zihieoxsp <= zihieoxsp;
  wcrcu <= '1';
  
  -- Multi-driven assignments
  tnhxnjzf <= tnhxnjzf;
  tnhxnjzf <= tnhxnjzf;
  s <= s;
  s <= s;
end a;



-- Seed after: 443101815670100091,13336116871805595947
