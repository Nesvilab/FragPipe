/*
 * This file is part of FragPipe.
 *
 * FragPipe is free software: you can redistribute it and/or modify
 * it under the terms of the GNU General Public License as published by
 * the Free Software Foundation, either version 3 of the License, or
 * (at your option) any later version.
 *
 * FragPipe is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the
 * GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License
 * along with FragPipe. If not, see <https://www.gnu.org/licenses/>.
 */

package org.nesvilab.fragpipe.tools.mbg;

public class MBGParams {
    private String residuesToAdd;
    private double maxGlycanQ;
    private int minPSMs;
    private double fdr;
    private int intGlycans;
    private int expandDB;
    private int maxSkips;
    private boolean allowChimeric;

    public boolean allowChimeric() {
        return allowChimeric;
    }

    public void setAllowChimeric(boolean allowChimeric) {
        this.allowChimeric = allowChimeric;
    }


    public int getMaxSkips() { return maxSkips;}

    public void setMaxSkips(int maxSkips) { this.maxSkips = maxSkips;}

    public int getExpandDB() {
        return expandDB;
    }

    public void setExpandDB(int expandDB) {
        this.expandDB = expandDB;
    }

    public double getFdr() {
        return fdr;
    }

    public void setFdr(double fdr) {
        this.fdr = fdr;
    }

    public int getMinGlycans() {
        return intGlycans;
    }

    public void setIntGlycans(int intGlycans) {
        this.intGlycans = intGlycans;
    }

    public String getResiduesToAdd() {
        return residuesToAdd;
    }

    public void setResiduesToAdd(String glycanDB) {
        this.residuesToAdd = glycanDB;
    }

    public double getMaxGlycanQ() {
        return maxGlycanQ;
    }

    public void setMaxGlycanQ(double maxGlycanQ) {
        this.maxGlycanQ = maxGlycanQ;
    }

    public int getMinPSMs() {
        return minPSMs;
    }

    public void setMinPSMs(int minPSMs) {
        this.minPSMs = minPSMs;
    }

    public MBGParams() {

    }

}
