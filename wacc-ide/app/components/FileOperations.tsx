'use client';

import { FolderOpenIcon, ArrowDownTrayIcon } from '@heroicons/react/24/outline';

interface FileOperationsProps {
  onFileLoad: (content: string) => void;
  currentCode: string;
}

export default function FileOperations({ onFileLoad, currentCode }: FileOperationsProps) {
  const handleFileImport = async (e: React.ChangeEvent<HTMLInputElement>) => {
    const file = e.target.files?.[0];
    if (!file) return;

    const text = await file.text();
    onFileLoad(text);
  };

  const handleFileExport = () => {
    const blob = new Blob([currentCode], { type: 'text/plain' });
    const url = URL.createObjectURL(blob);
    const a = document.createElement('a');
    a.href = url;
    a.download = 'program.wacc';
    document.body.appendChild(a);
    a.click();
    document.body.removeChild(a);
    URL.revokeObjectURL(url);
  };

  return (
    <div className="flex gap-2">
      <label className="flex items-center px-3 py-1.5 bg-[#1E40AF] text-white rounded-md hover:bg-[#1E3A8A] cursor-pointer transition-colors">
        <FolderOpenIcon className="h-5 w-5 mr-2" />
        Import
        <input
          type="file"
          accept=".wacc"
          onChange={handleFileImport}
          className="hidden"
        />
      </label>
      <button
        onClick={handleFileExport}
        className="flex items-center px-3 py-1.5 bg-emerald-600 text-white rounded-md hover:bg-emerald-700 transition-colors"
      >
        <ArrowDownTrayIcon className="h-5 w-5 mr-2" />
        Export
      </button>
    </div>
  );
} 