import { NextResponse } from 'next/server';
import { writeFile, unlink, readFile } from 'fs/promises';
import { exec } from 'child_process';
import { promisify } from 'util';
import path from 'path';

const execAsync = promisify(exec);

export async function POST(req: Request) {
  try {
    const { code } = await req.json();
    
    // Create a temporary WACC file with timestamp to avoid conflicts
    const timestamp = Date.now();
    const tempFileName = `temp_${timestamp}.wacc`;
    const tempFilePath = path.join(process.cwd(), '..', tempFileName);
    const asmFileName = tempFileName.replace('.wacc', '.s');
    const asmFilePath = path.join(process.cwd(), '..', asmFileName);
    
    // Write the code to the file
    await writeFile(tempFilePath, code);
    
    try {
      // Run the WACC compiler using scala run to generate assembly
      const { stdout: compilerOutput, stderr: compilerError } = await execAsync(
        `cd ${path.join(process.cwd(), '..')} && scala run . -- ${tempFileName}`,
        { cwd: path.join(process.cwd(), '..') }
      );

      console.log('Compiler output:', compilerOutput);
      console.log('Compiler error:', compilerError);

      // Check for compilation errors
      if (compilerError && !compilerError.includes("Successfully compiled")) {
        return NextResponse.json({ 
          error: compilerError,
          assembly: null
        });
      }

      // Read the assembly file
      let assembly = '';
      try {
        assembly = await readFile(asmFilePath, 'utf-8');
        console.log('Assembly content:', assembly);
      } catch (e) {
        console.error('Error reading assembly file:', e);
        return NextResponse.json({ 
          error: 'Failed to read assembly output',
          assembly: null
        });
      }

      if (!assembly) {
        return NextResponse.json({ 
          error: 'No assembly was generated',
          assembly: null
        });
      }

      // Run the compiled assembly
      try {
        const { stdout: execOutput, stderr: execError } = await execAsync(
          `./test.sh ${asmFileName}`,
          { cwd: path.join(process.cwd(), '..') }
        );

        console.log('Execution output:', execOutput);
        console.log('Execution error:', execError);

        // Check if there was a compilation error
        if (execError && execError.includes('error:')) {
          return NextResponse.json({ 
            error: execError,
            assembly: assembly
          });
        }

        // Extract the exit code from the output
        const exitCodeMatch = execOutput.match(/Program exited with code (\d+)/);
        const exitCode = exitCodeMatch ? parseInt(exitCodeMatch[1]) : 0;

        return NextResponse.json({ 
          output: execOutput,
          assembly: assembly,
          exitCode: exitCode
        });
      } catch (execError: any) {
        // If test.sh fails, still return the assembly
        console.log('Execution error:', execError);
        return NextResponse.json({ 
          error: execError.stderr || execError.message || 'Failed to run assembly',
          assembly: assembly
        });
      }

    } finally {
      // Clean up temporary files
      try {
        await unlink(tempFilePath);
      } catch (e) {
        console.error('Error cleaning up temporary files:', e);
      }
    }
  } catch (error: any) {
    console.error('Error running WACC code:', error);
    return NextResponse.json(
      { error: 'Failed to run WACC code' },
      { status: 500 }
    );
  }
} 