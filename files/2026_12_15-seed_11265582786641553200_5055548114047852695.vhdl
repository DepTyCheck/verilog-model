-- Seed: 11265582786641553200,5055548114047852695

library ieee;
use ieee.std_logic_1164.all;

entity xlje is
  port (a : out integer; hrtneobsag : linkage std_logic_vector(4 downto 0); mnunfrkx : inout std_logic; d : linkage time);
end xlje;

architecture zet of xlje is
  
begin
  -- Single-driven assignments
  a <= 2000;
  
  -- Multi-driven assignments
  mnunfrkx <= 'L';
  mnunfrkx <= 'X';
  mnunfrkx <= '1';
  mnunfrkx <= '1';
end zet;

library ieee;
use ieee.std_logic_1164.all;

entity aosobyu is
  port (ex : linkage std_logic; jlmpwoq : linkage severity_level; bzgnacxqve : out character);
end aosobyu;

library ieee;
use ieee.std_logic_1164.all;

architecture aahgt of aosobyu is
  signal wfakfp : time;
  signal tdns : std_logic;
  signal lpfk : integer;
  signal umno : time;
  signal myagacbaq : std_logic;
  signal zixosdowld : integer;
  signal fdjfyv : time;
  signal bkn : std_logic;
  signal qkvsh : std_logic_vector(4 downto 0);
  signal epzafwks : integer;
  signal knbmdh : time;
  signal y : std_logic;
  signal yxfpbdzynb : std_logic_vector(4 downto 0);
  signal pfgi : integer;
begin
  mcmbgnwwah : entity work.xlje
    port map (a => pfgi, hrtneobsag => yxfpbdzynb, mnunfrkx => y, d => knbmdh);
  jas : entity work.xlje
    port map (a => epzafwks, hrtneobsag => qkvsh, mnunfrkx => bkn, d => fdjfyv);
  vpjtyvuhb : entity work.xlje
    port map (a => zixosdowld, hrtneobsag => qkvsh, mnunfrkx => myagacbaq, d => umno);
  bybla : entity work.xlje
    port map (a => lpfk, hrtneobsag => qkvsh, mnunfrkx => tdns, d => wfakfp);
  
  -- Single-driven assignments
  bzgnacxqve <= bzgnacxqve;
  
  -- Multi-driven assignments
  yxfpbdzynb <= ('0', 'L', 'L', 'H', '0');
  myagacbaq <= 'X';
  yxfpbdzynb <= ('1', 'X', '1', 'L', 'U');
  yxfpbdzynb <= yxfpbdzynb;
end aahgt;

entity veavcqdmm is
  port (whk : buffer integer; wpyeay : inout severity_level);
end veavcqdmm;

library ieee;
use ieee.std_logic_1164.all;

architecture wkia of veavcqdmm is
  signal ybc : time;
  signal jxxkzyls : std_logic_vector(4 downto 0);
  signal sahywmpe : integer;
  signal gtkdcl : character;
  signal zkolwfclo : severity_level;
  signal zedozcel : std_logic;
begin
  tchohpbzr : entity work.aosobyu
    port map (ex => zedozcel, jlmpwoq => zkolwfclo, bzgnacxqve => gtkdcl);
  bakcibijky : entity work.xlje
    port map (a => sahywmpe, hrtneobsag => jxxkzyls, mnunfrkx => zedozcel, d => ybc);
  
  -- Single-driven assignments
  wpyeay <= wpyeay;
end wkia;

library ieee;
use ieee.std_logic_1164.all;

entity inyf is
  port (mpwpvkgov : in std_logic; errxifumyc : in time; bztfz : buffer bit_vector(2 to 1); aoywmq : linkage time);
end inyf;

library ieee;
use ieee.std_logic_1164.all;

architecture yvqtxnt of inyf is
  signal olnkptzap : std_logic;
  signal zecbdcn : std_logic_vector(4 downto 0);
  signal n : integer;
  signal qbhc : severity_level;
  signal salo : integer;
begin
  xdwqy : entity work.veavcqdmm
    port map (whk => salo, wpyeay => qbhc);
  g : entity work.xlje
    port map (a => n, hrtneobsag => zecbdcn, mnunfrkx => olnkptzap, d => aoywmq);
  
  -- Single-driven assignments
  bztfz <= bztfz;
end yvqtxnt;



-- Seed after: 15277276490833188830,5055548114047852695
