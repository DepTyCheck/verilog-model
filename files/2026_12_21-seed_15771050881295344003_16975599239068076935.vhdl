-- Seed: 15771050881295344003,16975599239068076935

library ieee;
use ieee.std_logic_1164.all;

entity t is
  port (zlpyaox : inout std_logic; i : linkage string(2 downto 4); he : out bit; hxkwuksb : inout std_logic_vector(2 downto 3));
end t;

architecture pt of t is
  
begin
  -- Single-driven assignments
  he <= he;
  
  -- Multi-driven assignments
  hxkwuksb <= (others => '0');
  zlpyaox <= 'H';
end pt;

library ieee;
use ieee.std_logic_1164.all;

entity jmljknxlhr is
  port (devfk : linkage integer; eqaou : buffer std_logic; mbuacvynu : out bit_vector(3 to 3); gqvyaj : out std_logic_vector(1 downto 1));
end jmljknxlhr;

library ieee;
use ieee.std_logic_1164.all;

architecture n of jmljknxlhr is
  signal bppr : std_logic_vector(2 downto 3);
  signal rss : bit;
  signal ud : string(2 downto 4);
  signal tac : std_logic;
  signal clpfzs : bit;
  signal ucdjvyseh : string(2 downto 4);
  signal ekplz : std_logic_vector(2 downto 3);
  signal hklurkn : bit;
  signal rxp : string(2 downto 4);
  signal b : std_logic;
begin
  otys : entity work.t
    port map (zlpyaox => b, i => rxp, he => hklurkn, hxkwuksb => ekplz);
  ykv : entity work.t
    port map (zlpyaox => eqaou, i => ucdjvyseh, he => clpfzs, hxkwuksb => ekplz);
  rhannewau : entity work.t
    port map (zlpyaox => tac, i => ud, he => rss, hxkwuksb => bppr);
  
  -- Single-driven assignments
  mbuacvynu <= (others => '1');
end n;

entity fyfh is
  port (aoesnfankr : linkage integer);
end fyfh;

architecture tla of fyfh is
  
begin
  
end tla;

entity nlsmpax is
  port (teolv : inout bit);
end nlsmpax;

library ieee;
use ieee.std_logic_1164.all;

architecture bnmpmd of nlsmpax is
  signal dbjehvr : std_logic_vector(2 downto 3);
  signal rwajnb : bit;
  signal wrrqsrbh : string(2 downto 4);
  signal neletk : std_logic;
  signal xvvxs : std_logic_vector(1 downto 1);
  signal w : bit_vector(3 to 3);
  signal v : std_logic;
  signal rrl : integer;
begin
  eiehxqm : entity work.jmljknxlhr
    port map (devfk => rrl, eqaou => v, mbuacvynu => w, gqvyaj => xvvxs);
  mopmtclsvt : entity work.t
    port map (zlpyaox => neletk, i => wrrqsrbh, he => rwajnb, hxkwuksb => dbjehvr);
  
  -- Multi-driven assignments
  v <= v;
  xvvxs <= "U";
  v <= v;
  v <= v;
end bnmpmd;



-- Seed after: 12742319917914641051,16975599239068076935
