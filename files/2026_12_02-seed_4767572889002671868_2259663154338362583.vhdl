-- Seed: 4767572889002671868,2259663154338362583

entity fzvnauf is
  port (ke : out integer);
end fzvnauf;

architecture axmle of fzvnauf is
  
begin
  -- Single-driven assignments
  ke <= ke;
end axmle;

entity lxyzzgyzch is
  port (cmkcsm : buffer bit);
end lxyzzgyzch;

architecture ehaxfsoyto of lxyzzgyzch is
  
begin
  -- Single-driven assignments
  cmkcsm <= cmkcsm;
end ehaxfsoyto;

entity amxkdm is
  port (o : inout integer);
end amxkdm;

architecture cg of amxkdm is
  signal wkmgovp : integer;
  signal vfpfaezcjb : bit;
  signal bpkphsnwe : integer;
begin
  ghzgczgj : entity work.fzvnauf
    port map (ke => bpkphsnwe);
  hpvg : entity work.lxyzzgyzch
    port map (cmkcsm => vfpfaezcjb);
  rarp : entity work.fzvnauf
    port map (ke => wkmgovp);
  ohc : entity work.fzvnauf
    port map (ke => o);
end cg;

entity kresdwg is
  port (ny : buffer time; svrtztgks : buffer string(1 downto 2));
end kresdwg;

architecture u of kresdwg is
  signal mygymqck : integer;
  signal cstn : integer;
  signal woykk : integer;
begin
  iq : entity work.amxkdm
    port map (o => woykk);
  jubo : entity work.amxkdm
    port map (o => cstn);
  ip : entity work.fzvnauf
    port map (ke => mygymqck);
  
  -- Single-driven assignments
  ny <= 16#7F0# fs;
  svrtztgks <= svrtztgks;
end u;



-- Seed after: 4328742378435814350,2259663154338362583
