-- Seed: 1302008719660627922,6550258720498920545

library ieee;
use ieee.std_logic_1164.all;

entity fwvsrtvad is
  port (yawpmjye : in integer; a : linkage std_logic_vector(3 to 3));
end fwvsrtvad;

architecture wfyyqktr of fwvsrtvad is
  
begin
  
end wfyyqktr;

entity wzv is
  port (pfwrf : out integer; xcosbjbn : in time);
end wzv;

library ieee;
use ieee.std_logic_1164.all;

architecture uwucksqsjs of wzv is
  signal yau : std_logic_vector(3 to 3);
  signal a : integer;
begin
  mlc : entity work.fwvsrtvad
    port map (yawpmjye => a, a => yau);
  
  -- Single-driven assignments
  a <= 1;
  pfwrf <= 0;
  
  -- Multi-driven assignments
  yau <= yau;
end uwucksqsjs;

entity wcjo is
  port (ufzqu : inout time; xitcuuqw : out boolean; efdxerbkm : buffer integer_vector(3 downto 1));
end wcjo;

library ieee;
use ieee.std_logic_1164.all;

architecture zaxpmg of wcjo is
  signal gxgvlxbkmc : std_logic_vector(3 to 3);
  signal owfvdpkrpb : std_logic_vector(3 to 3);
  signal uroiodfrkg : integer;
  signal wgpvid : std_logic_vector(3 to 3);
  signal cjkept : integer;
begin
  avrcb : entity work.fwvsrtvad
    port map (yawpmjye => cjkept, a => wgpvid);
  ncgth : entity work.fwvsrtvad
    port map (yawpmjye => uroiodfrkg, a => owfvdpkrpb);
  f : entity work.fwvsrtvad
    port map (yawpmjye => cjkept, a => gxgvlxbkmc);
  
  -- Single-driven assignments
  xitcuuqw <= xitcuuqw;
  
  -- Multi-driven assignments
  wgpvid <= "H";
  wgpvid <= (others => 'L');
  wgpvid <= wgpvid;
  wgpvid <= gxgvlxbkmc;
end zaxpmg;

library ieee;
use ieee.std_logic_1164.all;

entity fsnbkdqi is
  port (hjpwel : in std_logic_vector(1 to 4); dpsh : in real);
end fsnbkdqi;

architecture pkycza of fsnbkdqi is
  signal uwjzsjguaw : integer_vector(3 downto 1);
  signal ca : boolean;
  signal glfbn : time;
  signal ciazxorphq : integer_vector(3 downto 1);
  signal floxkmo : boolean;
  signal wckxpi : time;
  signal lir : time;
  signal czcedzwzb : integer;
begin
  dntmluojk : entity work.wzv
    port map (pfwrf => czcedzwzb, xcosbjbn => lir);
  eoowmxcv : entity work.wcjo
    port map (ufzqu => wckxpi, xitcuuqw => floxkmo, efdxerbkm => ciazxorphq);
  monkjiguu : entity work.wcjo
    port map (ufzqu => glfbn, xitcuuqw => ca, efdxerbkm => uwjzsjguaw);
  
  -- Single-driven assignments
  lir <= glfbn;
end pkycza;



-- Seed after: 845494955305268424,6550258720498920545
