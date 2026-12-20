-- Seed: 1606532001090499268,14388069477362555709

entity hifkj is
  port (dwm : buffer time);
end hifkj;

architecture t of hifkj is
  
begin
  -- Single-driven assignments
  dwm <= 1 min;
end t;

entity llj is
  port (eaen : buffer bit; owclfemtp : out time);
end llj;

architecture uantnjub of llj is
  signal rkpujqblys : time;
begin
  deqxy : entity work.hifkj
    port map (dwm => owclfemtp);
  da : entity work.hifkj
    port map (dwm => rkpujqblys);
  
  -- Single-driven assignments
  eaen <= '0';
end uantnjub;



-- Seed after: 10038331272883808329,14388069477362555709
