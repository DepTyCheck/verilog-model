-- Seed: 2657365082066026733,10850445930471280403

library ieee;
use ieee.std_logic_1164.all;

entity ba is
  port (ivxzprhoxe : out std_logic_vector(2 downto 2); ma : in string(4 downto 3));
end ba;

architecture pjkxci of ba is
  
begin
  -- Multi-driven assignments
  ivxzprhoxe <= (others => 'X');
  ivxzprhoxe <= ivxzprhoxe;
  ivxzprhoxe <= (others => '1');
end pjkxci;

entity xt is
  port (xkcmo : out time_vector(2 downto 4); fhezabq : linkage time);
end xt;

library ieee;
use ieee.std_logic_1164.all;

architecture rryghdr of xt is
  signal rbrc : std_logic_vector(2 downto 2);
  signal bjfk : string(4 downto 3);
  signal svzdfc : std_logic_vector(2 downto 2);
begin
  mcoby : entity work.ba
    port map (ivxzprhoxe => svzdfc, ma => bjfk);
  fiyf : entity work.ba
    port map (ivxzprhoxe => svzdfc, ma => bjfk);
  culrvmfwoy : entity work.ba
    port map (ivxzprhoxe => rbrc, ma => bjfk);
  lpfxzued : entity work.ba
    port map (ivxzprhoxe => svzdfc, ma => bjfk);
  
  -- Single-driven assignments
  xkcmo <= (others => 0 ns);
  bjfk <= ('k', 'i');
  
  -- Multi-driven assignments
  svzdfc <= (others => 'Z');
  svzdfc <= rbrc;
  svzdfc <= (others => 'L');
end rryghdr;

library ieee;
use ieee.std_logic_1164.all;

entity dwcdhyqbum is
  port (bzij : linkage character; kfzkq : in boolean_vector(1 to 4); v : buffer std_logic_vector(1 downto 2); xfbsshej : in integer);
end dwcdhyqbum;

library ieee;
use ieee.std_logic_1164.all;

architecture wmgkeanbe of dwcdhyqbum is
  signal hlsqpsrhwf : time;
  signal vgiv : time_vector(2 downto 4);
  signal osfnqwxqt : string(4 downto 3);
  signal ndz : std_logic_vector(2 downto 2);
  signal qubf : time;
  signal ye : time_vector(2 downto 4);
begin
  rdhm : entity work.xt
    port map (xkcmo => ye, fhezabq => qubf);
  zhxecgbw : entity work.ba
    port map (ivxzprhoxe => ndz, ma => osfnqwxqt);
  impwavnpg : entity work.xt
    port map (xkcmo => vgiv, fhezabq => hlsqpsrhwf);
  
  -- Single-driven assignments
  osfnqwxqt <= ('k', 't');
end wmgkeanbe;



-- Seed after: 18336883362801851363,10850445930471280403
