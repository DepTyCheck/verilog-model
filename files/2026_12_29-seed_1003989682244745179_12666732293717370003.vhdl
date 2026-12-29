-- Seed: 1003989682244745179,12666732293717370003

entity d is
  port (lvnxhnmjpf : out bit; dipwc : buffer time);
end d;

architecture mtrmgeo of d is
  
begin
  -- Single-driven assignments
  dipwc <= 8#1.66# us;
  lvnxhnmjpf <= '0';
end mtrmgeo;

library ieee;
use ieee.std_logic_1164.all;

entity rlyrwdnpx is
  port (aepnjnpk : in std_logic_vector(4 downto 2); ogtswb : buffer time; pr : buffer bit);
end rlyrwdnpx;

architecture tpie of rlyrwdnpx is
  signal sft : bit;
  signal vjnyspdkm : time;
  signal qf : time;
  signal sy : bit;
begin
  ox : entity work.d
    port map (lvnxhnmjpf => sy, dipwc => qf);
  yzgv : entity work.d
    port map (lvnxhnmjpf => pr, dipwc => vjnyspdkm);
  w : entity work.d
    port map (lvnxhnmjpf => sft, dipwc => ogtswb);
end tpie;

entity vjok is
  port (sabxre : buffer boolean);
end vjok;

library ieee;
use ieee.std_logic_1164.all;

architecture jywzhahht of vjok is
  signal gzanlzrls : bit;
  signal adzrjozd : time;
  signal rmvu : std_logic_vector(4 downto 2);
  signal arbacll : time;
  signal ibjrnogbsv : bit;
  signal fmsrwm : time;
  signal i : bit;
  signal mb : time;
  signal lkdjo : bit;
begin
  pblklkv : entity work.d
    port map (lvnxhnmjpf => lkdjo, dipwc => mb);
  vng : entity work.d
    port map (lvnxhnmjpf => i, dipwc => fmsrwm);
  gsmlidm : entity work.d
    port map (lvnxhnmjpf => ibjrnogbsv, dipwc => arbacll);
  xuj : entity work.rlyrwdnpx
    port map (aepnjnpk => rmvu, ogtswb => adzrjozd, pr => gzanlzrls);
  
  -- Single-driven assignments
  sabxre <= sabxre;
  
  -- Multi-driven assignments
  rmvu <= "LZ1";
  rmvu <= rmvu;
end jywzhahht;



-- Seed after: 8641601451841040579,12666732293717370003
