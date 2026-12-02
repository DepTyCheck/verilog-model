-- Seed: 10767658602649527400,2259663154338362583

entity tfagsiyhy is
  port (cv : buffer real; rvraintz : linkage time; ovrf : in time);
end tfagsiyhy;

architecture dij of tfagsiyhy is
  
begin
  -- Single-driven assignments
  cv <= cv;
end dij;

entity bzlfajsgb is
  port (ymwaearlsk : out real; mmzmewiwz : in string(3 downto 1));
end bzlfajsgb;

architecture oruehcqha of bzlfajsgb is
  signal uknlms : time;
  signal kaouka : real;
  signal cysr : time;
  signal bxig : time;
  signal qwacxsx : real;
  signal fkpvcgdcac : time;
  signal bznorxozyl : time;
  signal biswgpjs : time;
  signal thych : real;
begin
  apu : entity work.tfagsiyhy
    port map (cv => thych, rvraintz => biswgpjs, ovrf => bznorxozyl);
  kzxqlczw : entity work.tfagsiyhy
    port map (cv => ymwaearlsk, rvraintz => fkpvcgdcac, ovrf => fkpvcgdcac);
  wzw : entity work.tfagsiyhy
    port map (cv => qwacxsx, rvraintz => bxig, ovrf => cysr);
  dkjrvh : entity work.tfagsiyhy
    port map (cv => kaouka, rvraintz => uknlms, ovrf => biswgpjs);
  
  -- Single-driven assignments
  cysr <= biswgpjs;
end oruehcqha;

library ieee;
use ieee.std_logic_1164.all;

entity b is
  port (fwucv : buffer std_logic; yrpehlyu : inout real);
end b;

architecture mn of b is
  signal auzlgt : string(3 downto 1);
  signal dhximjrgd : real;
  signal xtna : time;
begin
  fj : entity work.tfagsiyhy
    port map (cv => yrpehlyu, rvraintz => xtna, ovrf => xtna);
  bqclktnkh : entity work.bzlfajsgb
    port map (ymwaearlsk => dhximjrgd, mmzmewiwz => auzlgt);
  
  -- Multi-driven assignments
  fwucv <= fwucv;
end mn;



-- Seed after: 8363010147477970299,2259663154338362583
