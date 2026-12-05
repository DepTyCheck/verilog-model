-- Seed: 2301435077246204951,2367547912866441307

library ieee;
use ieee.std_logic_1164.all;

entity lvfo is
  port (fgaefw : out std_logic_vector(3 downto 3); th : buffer std_logic_vector(0 to 2); jew : buffer time; pcwa : inout std_logic_vector(2 downto 1));
end lvfo;

architecture muxaptqnf of lvfo is
  
begin
  -- Single-driven assignments
  jew <= 1 hr;
  
  -- Multi-driven assignments
  th <= th;
  pcwa <= pcwa;
  th <= th;
end muxaptqnf;

entity mkdiap is
  port (aqd : in character; qblzmi : out time);
end mkdiap;

library ieee;
use ieee.std_logic_1164.all;

architecture urrgrdf of mkdiap is
  signal llu : std_logic_vector(2 downto 1);
  signal ieo : time;
  signal ashc : std_logic_vector(0 to 2);
  signal jgmyxtl : std_logic_vector(2 downto 1);
  signal hqq : time;
  signal grzkbc : std_logic_vector(0 to 2);
  signal pkxc : std_logic_vector(3 downto 3);
  signal fqckt : std_logic_vector(2 downto 1);
  signal eqmf : std_logic_vector(0 to 2);
  signal exwfnk : std_logic_vector(3 downto 3);
  signal i : std_logic_vector(2 downto 1);
  signal hp : time;
  signal x : std_logic_vector(0 to 2);
  signal kfkxe : std_logic_vector(3 downto 3);
begin
  ocrkhdbg : entity work.lvfo
    port map (fgaefw => kfkxe, th => x, jew => hp, pcwa => i);
  cxpxpeyq : entity work.lvfo
    port map (fgaefw => exwfnk, th => eqmf, jew => qblzmi, pcwa => fqckt);
  kizcvpu : entity work.lvfo
    port map (fgaefw => pkxc, th => grzkbc, jew => hqq, pcwa => jgmyxtl);
  d : entity work.lvfo
    port map (fgaefw => pkxc, th => ashc, jew => ieo, pcwa => llu);
  
  -- Multi-driven assignments
  exwfnk <= "H";
end urrgrdf;

library ieee;
use ieee.std_logic_1164.all;

entity zjsrritpf is
  port (fwhapqthf : out real; clzvxxes : linkage std_logic; uxhkclp : buffer integer);
end zjsrritpf;

library ieee;
use ieee.std_logic_1164.all;

architecture etjh of zjsrritpf is
  signal pkv : time;
  signal lnzpdzfkf : std_logic_vector(2 downto 1);
  signal meaozb : time;
  signal voyqkirrpx : std_logic_vector(0 to 2);
  signal yfnofoihsv : std_logic_vector(2 downto 1);
  signal llhkaipvdy : time;
  signal noun : std_logic_vector(0 to 2);
  signal uspe : std_logic_vector(3 downto 3);
begin
  idbg : entity work.lvfo
    port map (fgaefw => uspe, th => noun, jew => llhkaipvdy, pcwa => yfnofoihsv);
  zvpnedgybk : entity work.lvfo
    port map (fgaefw => uspe, th => voyqkirrpx, jew => meaozb, pcwa => lnzpdzfkf);
  gsdyiu : entity work.lvfo
    port map (fgaefw => uspe, th => noun, jew => pkv, pcwa => lnzpdzfkf);
  
  -- Multi-driven assignments
  uspe <= (others => '1');
  uspe <= uspe;
end etjh;



-- Seed after: 10593686372018669355,2367547912866441307
